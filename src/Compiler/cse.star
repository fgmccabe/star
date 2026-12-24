star.compiler.cse{
  import star.

  import star.compiler.location.
  import star.compiler.ltipe.
  import star.compiler.term.
  import star.compiler.types.

  -- Local CSE (reusing already-bound pure .cNth / .cECall expressions)
  -- and LICM (hoisting loop-invariant pure .cNth / .cECall out of .aWhile).
  maxHoists:integer.
  maxHoists = 8.

  public cseLicmDefs:(cons[cDefn]) => cons[cDefn].
  cseLicmDefs(Defs) => (Defs//optDef).

  optDef:(cDefn) => cDefn.
  optDef(.fnDef(Lc,Nm,Tp,Args,Body)) => .fnDef(Lc,Nm,Tp,Args,cseExp(Body,([]:map[string,cV]))).
  optDef(.prDef(Lc,Nm,Tp,Args,Act)) => .prDef(Lc,Nm,Tp,Args,cseAct(Act,([]:map[string,cV]))).
  optDef(.glDef(Lc,Nm,Tp,Val)) => .glDef(Lc,Nm,Tp,cseExp(Val,([]:map[string,cV]))).
  optDef(D) default => D.

  isPureECall:(string) => boolean.
  isPureECall(Nm) => case Nm in {
    | "_int_plus" => .true
    | "_int_minus" => .true
    | "_int_times" => .true
    | "_int_eq" => .true
    | "_int_lt" => .true
    | "_int_ge" => .true
    | "_int_abs" => .true
    | "_int_hash" => .true
    | "_flt_plus" => .true
    | "_flt_minus" => .true
    | "_flt_times" => .true
    | "_flt_fma" => .true
    | "_flt_eq" => .true
    | "_flt_lt" => .true
    | "_flt_ge" => .true
    | "_flt_abs" => .true
    | "_flt_hash" => .true
    | "_band" => .true
    | "_bor" => .true
    | "_bxor" => .true
    | "_blsl" => .true
    | "_blsr" => .true
    | "_basr" => .true
    | "_bnot" => .true
    | "_str_len" => .true
    | "_str_eq" => .true
    | "_str_lt" => .true
    | "_str_ge" => .true
    | "_chr_eq" => .true
    | "_chr_lt" => .true
    | "_chr_ge" => .true
    | _ default => .false
  }

  isPureExpr:(cExp) => boolean.
  isPureExpr(E) => case E in {
    | .cInt(_,_) => .true
    | .cBig(_,_) => .true
    | .cFlt(_,_) => .true
    | .cChar(_,_) => .true
    | .cString(_,_) => .true
    | .cVar(_,_) => .true
    | .cNth(_,R,_,_) => isPureExpr(R)
    | .cECall(_,Op,Args,_) => isPureECall(Op) && {? A in Args *> isPureExpr(A) ?}
    | _ default => .false
  }

  isCseable:(cExp) => boolean.
  isCseable(E) => case E in {
    | .cNth(_,R,_,_) => isPureExpr(R)
    | .cECall(_,Op,Args,_) => isPureECall(Op) && ~isEmpty(Args) && {? A in Args *> isPureExpr(A) ?}
    | _ default => .false
  }

  exprKey:(cExp) => string.
  exprKey(E) => case E in {
    | .cVar(_,.cV(Nm,Tp)) => "V("++Nm++":"++disp(Tp)++")"
    | .cInt(_,I) => "I("++disp(I)++")"
    | .cBig(_,B) => "B("++disp(B)++")"
    | .cFlt(_,F) => "F("++disp(_float_bits(F))++")"
    | .cChar(_,C) => "C("++disp(C)++")"
    | .cString(_,S) => "S("++disp(S)++")"
    | .cTerm(_,Op,Ix,Args) => "T("++Op++"#"++disp(Ix)++":["++interleave(Args//exprKey,",")*++"])"
    | .cNth(_,R,Ix,Tp) => "N("++exprKey(R)++"."++disp(Ix)++":"++disp(Tp)++")"
    | .cECall(_,Op,Args,Tp) => "E("++Op++"["++interleave(Args//exprKey,",")*++"]:"++disp(Tp)++")"
    | _ default => disp(E)++":"++disp(typeOf(E))
  }

  mentionsVar:(cExp,string) => boolean.
  mentionsVar(E,Nm) => present(E,(X)=>(.cVar(_,.cV(VN,_)).=X && VN == Nm)).

  -- Drop CSE entries that reference a variable named Nm.
  dropCseVar:(map[string,cV],string) => map[string,cV].
  dropCseVar(Mp,Nm) => ixLeft((K,V,Acc)=>(
    (vName(V) == Nm || strContains(K,"V("++Nm++":")) ?? Acc || Acc[K->V]
  ),([]:map[string,cV]),Mp).

  dropAllNth:(map[string,cV]) => map[string,cV].
  dropAllNth(Mp) => ixLeft((K,V,Acc)=>(
    strContains(K,"N(") ?? Acc || Acc[K->V]
  ),([]:map[string,cV]),Mp).

  -- Explicit walk because term.star's presentAlgebra does not invoke ET on .cSetNth/.cValof.
  hasSetNthExp:(cExp) => boolean.
  hasSetNthExp(E) => case E in {
    | .cSetNth(_,_,_,_) => .true
    | .cValof(_,A,_) => hasSetNthAct(A)
    | .cTerm(_,_,_,Args) => anySetNthExp(Args)
    | .cNth(_,R,_,_) => hasSetNthExp(R)
    | .cClos(_,_,_,Fr,_) => hasSetNthExp(Fr)
    | .cCel(_,X,_) => hasSetNthExp(X)
    | .cGet(_,X,_) => hasSetNthExp(X)
    | .cSvDrf(_,X,_) => hasSetNthExp(X)
    | .cSvSet(_,L,R) => hasSetNthExp(L) || hasSetNthExp(R)
    | .cCall(_,_,Args,_) => anySetNthExp(Args)
    | .cOCall(_,Op,Args,_) => hasSetNthExp(Op) || anySetNthExp(Args)
    | .cECall(_,_,Args,_) => anySetNthExp(Args)
    | .cXECall(_,_,Args,_,Tk) => anySetNthExp(Args) || hasSetNthExp(Tk)
    | .cSeq(_,L,R) => hasSetNthExp(L) || hasSetNthExp(R)
    | .cCnj(_,L,R) => hasSetNthExp(L) || hasSetNthExp(R)
    | .cDsj(_,L,R) => hasSetNthExp(L) || hasSetNthExp(R)
    | .cNeg(_,R) => hasSetNthExp(R)
    | .cCnd(_,G,L,R) => hasSetNthExp(G) || hasSetNthExp(L) || hasSetNthExp(R)
    | .cLtt(_,_,B,Inn) => hasSetNthExp(B) || hasSetNthExp(Inn)
    | .cCase(_,G,Cs,D,_) => hasSetNthExp(G) || hasSetNthExpCases(Cs) || hasSetNthExp(D)
    | .cIxCase(_,G,Cs,D,_) => hasSetNthExp(G) || hasSetNthExpCases(Cs) || hasSetNthExp(D)
    | .cMatch(_,P,X) => hasSetNthExp(P) || hasSetNthExp(X)
    | .cResum(_,L,R,_) => hasSetNthExp(L) || hasSetNthExp(R)
    | .cSusp(_,L,R,_) => hasSetNthExp(L) || hasSetNthExp(R)
    | .cVarNme(_,_,V,X) => hasSetNthExp(V) || hasSetNthExp(X)
    | .cTry(_,B,_,_,H,_) => hasSetNthExp(B) || hasSetNthExp(H)
    | .cThrw(_,Tk,X,_) => hasSetNthExp(Tk) || hasSetNthExp(X)
    | _ default => .false
  }

  anySetNthExp:(cons[cExp]) => boolean.
  anySetNthExp([]) => .false.
  anySetNthExp([E,..Es]) => hasSetNthExp(E) || anySetNthExp(Es).

  hasSetNthExpCases:(cons[cCase[cExp]]) => boolean.
  hasSetNthExpCases([]) => .false.
  hasSetNthExpCases([(_,_,R),..Cs]) => hasSetNthExp(R) || hasSetNthExpCases(Cs).

  hasSetNthAct:(aAction) => boolean.
  hasSetNthAct(A) => case A in {
    | .aSetNth(_,_,_,_) => .true
    | .aSeq(_,L,R) => hasSetNthAct(L) || hasSetNthAct(R)
    | .aLbld(_,_,Inn) => hasSetNthAct(Inn)
    | .aValis(_,E) => hasSetNthExp(E)
    | .aDo(_,E) => hasSetNthExp(E)
    | .aDefn(_,_,E) => hasSetNthExp(E)
    | .aMatch(_,_,E) => hasSetNthExp(E)
    | .aAsgn(_,L,R) => hasSetNthExp(L) || hasSetNthExp(R)
    | .aCase(_,G,Cs,D) => hasSetNthExp(G) || hasSetNthCases(Cs) || hasSetNthAct(D)
    | .aIxCase(_,G,Cs,D) => hasSetNthExp(G) || hasSetNthCases(Cs) || hasSetNthAct(D)
    | .aIftte(_,G,T,E) => hasSetNthExp(G) || hasSetNthAct(T) || hasSetNthAct(E)
    | .aWhile(_,G,B) => hasSetNthExp(G) || hasSetNthAct(B)
    | .aTry(_,B,_,_,H) => hasSetNthAct(B) || hasSetNthAct(H)
    | .aThrw(_,Tk,E) => hasSetNthExp(Tk) || hasSetNthExp(E)
    | .aLtt(_,_,B,Inn) => hasSetNthExp(B) || hasSetNthAct(Inn)
    | .aVarNme(_,_,V,Inn) => hasSetNthExp(V) || hasSetNthAct(Inn)
    | _ default => .false
  }

  hasSetNthCases:(cons[cCase[aAction]]) => boolean.
  hasSetNthCases([]) => .false.
  hasSetNthCases([(_,_,R),..Cs]) => hasSetNthAct(R) || hasSetNthCases(Cs).

  strContains:(string,string) => boolean.
  strContains(S,Sub) => _ ?= strFind(S,Sub,0).

  dropCseBound:(map[string,cV],cExp) => map[string,cV].
  dropCseBound(Mp,Ptn) => foldLeft((.cV(Nm,_),M)=>dropCseVar(M,Nm),Mp,ptnVrs(Ptn,[])).

  dropCseCond:(map[string,cV],cExp) => map[string,cV].
  dropCseCond(Mp,G) => foldLeft((.cV(Nm,_),M)=>dropCseVar(M,Nm),Mp,glVars(G,[])).

  dropCseMut:(map[string,cV],set[string]) => map[string,cV].
  dropCseMut(Mp,Mod) => foldLeft((Nm,M)=>dropCseVar(M,Nm),Mp,Mod).

  -- Collect all variable names defined or mutated inside a loop.
  collectLoopVarsExp:(cExp,ref set[string],ref boolean) => ().
  collectLoopVarsExp(E,S,HasSetNth) => case E in {
    | .cLtt(_,V,B,Inn) => valof{
      collectLoopVarsExp(B,S,HasSetNth);
      S := (S!) \+ vName(V);
      collectLoopVarsExp(Inn,S,HasSetNth);
      valis ()
    }
    | .cCnj(_,L,R) => valof{
      for .cV(Nm,_) in glVars(L,[]) do S := (S!) \+ Nm;
      collectLoopVarsExp(L,S,HasSetNth);
      collectLoopVarsExp(R,S,HasSetNth);
      valis ()
    }
    | .cCnd(_,G,L,R) => valof{
      for .cV(Nm,_) in glVars(G,[]) do S := (S!) \+ Nm;
      collectLoopVarsExp(G,S,HasSetNth);
      collectLoopVarsExp(L,S,HasSetNth);
      collectLoopVarsExp(R,S,HasSetNth);
      valis ()
    }
    | .cCase(_,G,Cs,D,_) => valof{
      collectLoopVarsExp(G,S,HasSetNth);
      for (_,P,R) in Cs do {
        for .cV(Nm,_) in ptnVrs(P,[]) do S := (S!) \+ Nm;
        collectLoopVarsExp(R,S,HasSetNth);
      };
      collectLoopVarsExp(D,S,HasSetNth);
      valis ()
    }
    | .cIxCase(_,G,Cs,D,_) => valof{
      collectLoopVarsExp(G,S,HasSetNth);
      for (_,P,R) in Cs do {
        for .cV(Nm,_) in ptnVrs(P,[]) do S := (S!) \+ Nm;
        collectLoopVarsExp(R,S,HasSetNth);
      };
      collectLoopVarsExp(D,S,HasSetNth);
      valis ()
    }
    | .cTerm(_,_,_,Args) => valof{ for A in Args do collectLoopVarsExp(A,S,HasSetNth); valis () }
    | .cNth(_,R,_,_) => collectLoopVarsExp(R,S,HasSetNth)
    | .cSetNth(_,R,_,V) => valof{
      HasSetNth := .true;
      if .cVar(_,.cV(Nm,_)).=R then S := (S!) \+ Nm;
      collectLoopVarsExp(R,S,HasSetNth);
      collectLoopVarsExp(V,S,HasSetNth);
      valis ()
    }
    | .cClos(_,_,_,Fr,_) => collectLoopVarsExp(Fr,S,HasSetNth)
    | .cCel(_,X,_) => collectLoopVarsExp(X,S,HasSetNth)
    | .cGet(_,X,_) => collectLoopVarsExp(X,S,HasSetNth)
    | .cSvDrf(_,X,_) => collectLoopVarsExp(X,S,HasSetNth)
    | .cSvSet(_,L,R) => valof{ collectLoopVarsExp(L,S,HasSetNth); collectLoopVarsExp(R,S,HasSetNth); valis () }
    | .cCall(_,_,Args,_) => valof{ for A in Args do collectLoopVarsExp(A,S,HasSetNth); valis () }
    | .cOCall(_,Op,Args,_) => valof{ collectLoopVarsExp(Op,S,HasSetNth); for A in Args do collectLoopVarsExp(A,S,HasSetNth); valis () }
    | .cECall(_,_,Args,_) => valof{ for A in Args do collectLoopVarsExp(A,S,HasSetNth); valis () }
    | .cXECall(_,_,Args,_,Tk) => valof{ for A in Args do collectLoopVarsExp(A,S,HasSetNth); collectLoopVarsExp(Tk,S,HasSetNth); valis () }
    | .cSeq(_,L,R) => valof{ collectLoopVarsExp(L,S,HasSetNth); collectLoopVarsExp(R,S,HasSetNth); valis () }
    | .cDsj(_,L,R) => valof{ collectLoopVarsExp(L,S,HasSetNth); collectLoopVarsExp(R,S,HasSetNth); valis () }
    | .cNeg(_,R) => collectLoopVarsExp(R,S,HasSetNth)
    | .cMatch(_,P,X) => valof{
      for .cV(Nm,_) in ptnVrs(P,[]) do S := (S!) \+ Nm;
      collectLoopVarsExp(X,S,HasSetNth);
      valis ()
    }
    | .cResum(_,L,R,_) => valof{ collectLoopVarsExp(L,S,HasSetNth); collectLoopVarsExp(R,S,HasSetNth); valis () }
    | .cSusp(_,L,R,_) => valof{ collectLoopVarsExp(L,S,HasSetNth); collectLoopVarsExp(R,S,HasSetNth); valis () }
    | .cVarNme(_,_,V,X) => valof{ collectLoopVarsExp(V,S,HasSetNth); collectLoopVarsExp(X,S,HasSetNth); valis () }
    | .cTry(_,B,Tk,Ev,H,_) => valof{
      for .cV(Nm,_) in ptnVrs(Tk,[]) do S := (S!) \+ Nm;
      for .cV(Nm,_) in ptnVrs(Ev,[]) do S := (S!) \+ Nm;
      collectLoopVarsExp(B,S,HasSetNth);
      collectLoopVarsExp(H,S,HasSetNth);
      valis ()
    }
    | .cThrw(_,Tk,X,_) => valof{ collectLoopVarsExp(Tk,S,HasSetNth); collectLoopVarsExp(X,S,HasSetNth); valis () }
    | .cValof(_,A,_) => collectLoopVarsAct(A,S,HasSetNth)
    | _ default => ()
  }

  collectLoopVarsAct:(aAction,ref set[string],ref boolean) => ().
  collectLoopVarsAct(A,S,HasSetNth) => case A in {
    | .aSeq(_,L,R) => valof{ collectLoopVarsAct(L,S,HasSetNth); collectLoopVarsAct(R,S,HasSetNth); valis () }
    | .aDefn(_,P,E) => valof{
      for .cV(Nm,_) in ptnVrs(P,[]) do S := (S!) \+ Nm;
      collectLoopVarsExp(E,S,HasSetNth);
      valis ()
    }
    | .aMatch(_,P,E) => valof{
      for .cV(Nm,_) in ptnVrs(P,[]) do S := (S!) \+ Nm;
      collectLoopVarsExp(E,S,HasSetNth);
      valis ()
    }
    | .aAsgn(_,.cVar(_,.cV(Nm,_)),E) => valof{
      S := (S!) \+ Nm;
      collectLoopVarsExp(E,S,HasSetNth);
      valis ()
    }
    | .aAsgn(_,L,R) => valof{ collectLoopVarsExp(L,S,HasSetNth); collectLoopVarsExp(R,S,HasSetNth); valis () }
    | .aLtt(_,V,B,Inn) => valof{
      S := (S!) \+ vName(V);
      collectLoopVarsExp(B,S,HasSetNth);
      collectLoopVarsAct(Inn,S,HasSetNth);
      valis ()
    }
    | .aIftte(_,G,T,E) => valof{
      for .cV(Nm,_) in glVars(G,[]) do S := (S!) \+ Nm;
      collectLoopVarsExp(G,S,HasSetNth);
      collectLoopVarsAct(T,S,HasSetNth);
      collectLoopVarsAct(E,S,HasSetNth);
      valis ()
    }
    | .aWhile(_,G,B) => valof{
      for .cV(Nm,_) in glVars(G,[]) do S := (S!) \+ Nm;
      collectLoopVarsExp(G,S,HasSetNth);
      collectLoopVarsAct(B,S,HasSetNth);
      valis ()
    }
    | .aCase(_,G,Cs,D) => valof{
      collectLoopVarsExp(G,S,HasSetNth);
      for (_,P,R) in Cs do {
        for .cV(Nm,_) in ptnVrs(P,[]) do S := (S!) \+ Nm;
        collectLoopVarsAct(R,S,HasSetNth);
      };
      collectLoopVarsAct(D,S,HasSetNth);
      valis ()
    }
    | .aIxCase(_,G,Cs,D) => valof{
      collectLoopVarsExp(G,S,HasSetNth);
      for (_,P,R) in Cs do {
        for .cV(Nm,_) in ptnVrs(P,[]) do S := (S!) \+ Nm;
        collectLoopVarsAct(R,S,HasSetNth);
      };
      collectLoopVarsAct(D,S,HasSetNth);
      valis ()
    }
    | .aTry(_,B,Tk,Ev,H) => valof{
      for .cV(Nm,_) in ptnVrs(Tk,[]) do S := (S!) \+ Nm;
      for .cV(Nm,_) in ptnVrs(Ev,[]) do S := (S!) \+ Nm;
      collectLoopVarsAct(B,S,HasSetNth);
      collectLoopVarsAct(H,S,HasSetNth);
      valis ()
    }
    | .aLbld(_,_,Inn) => collectLoopVarsAct(Inn,S,HasSetNth)
    | .aValis(_,E) => collectLoopVarsExp(E,S,HasSetNth)
    | .aDo(_,E) => collectLoopVarsExp(E,S,HasSetNth)
    | .aSetNth(_,R,_,V) => valof{
      HasSetNth := .true;
      if .cVar(_,.cV(Nm,_)).=R then S := (S!) \+ Nm;
      collectLoopVarsExp(R,S,HasSetNth);
      collectLoopVarsExp(V,S,HasSetNth);
      valis ()
    }
    | .aThrw(_,Tk,E) => valof{ collectLoopVarsExp(Tk,S,HasSetNth); collectLoopVarsExp(E,S,HasSetNth); valis () }
    | .aVarNme(_,_,V,Inn) => valof{ collectLoopVarsExp(V,S,HasSetNth); collectLoopVarsAct(Inn,S,HasSetNth); valis () }
    | _ default => ()
  }

  isInvariant:(cExp,set[string],boolean) => boolean.
  isInvariant(E,Mod,AllowNth) => case E in {
    | .cVar(_,.cV(Nm,_)) => ~(Nm .<. Mod)
    | .cInt(_,_) => .true
    | .cBig(_,_) => .true
    | .cFlt(_,_) => .true
    | .cChar(_,_) => .true
    | .cString(_,_) => .true
    | .cNth(_,R,_,_) => AllowNth && isInvariant(R,Mod,AllowNth)
    | .cECall(_,Op,Args,_) => isPureECall(Op) && {? A in Args *> isInvariant(A,Mod,AllowNth) ?}
    | _ default => .false
  }

  hoistExp:(cExp,set[string],boolean,ref cons[(cV,cExp)],ref map[string,cV],ref integer) => cExp.
  hoistExp(E,Mod,AllowNth,Hoists,HMap,Cnt) => valof{
    if isCseable(E) && isInvariant(E,Mod,AllowNth) then {
      K = exprKey(E);
      if V ?= (HMap!)[K] then
        valis .cVar(locOf(E),V)
      else if Cnt! < maxHoists then {
        Cnt := Cnt! + 1;
        HV = genVar("licm",typeOf(E));
        Hoists := [(HV,E),..Hoists!];
        HMap := (HMap!)[K->HV];
        valis .cVar(locOf(E),HV)
      }
    };
    valis case E in {
      | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>hoistExp(A,Mod,AllowNth,Hoists,HMap,Cnt)))
      | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,hoistExp(R,Mod,AllowNth,Hoists,HMap,Cnt),Ix,Tp)
      | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>hoistExp(A,Mod,AllowNth,Hoists,HMap,Cnt)),Tp)
      | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//((A)=>hoistExp(A,Mod,AllowNth,Hoists,HMap,Cnt)),Tp)
      | .cOCall(Lc,Op,Args,Tp) =>
        .cOCall(Lc,hoistExp(Op,Mod,AllowNth,Hoists,HMap,Cnt),Args//((A)=>hoistExp(A,Mod,AllowNth,Hoists,HMap,Cnt)),Tp)
      | .cCnj(Lc,L,R) => .cCnj(Lc,hoistExp(L,Mod,AllowNth,Hoists,HMap,Cnt),R)
      | .cDsj(Lc,L,R) => .cDsj(Lc,hoistExp(L,Mod,AllowNth,Hoists,HMap,Cnt),R)
      | .cNeg(Lc,R) => .cNeg(Lc,hoistExp(R,Mod,AllowNth,Hoists,HMap,Cnt))
      | .cLtt(Lc,V,B,Inn) => valof{
        NB = hoistExp(B,Mod,AllowNth,Hoists,HMap,Cnt);
        NI = hoistExp(Inn,Mod \+ vName(V),AllowNth,Hoists,HMap,Cnt);
        valis .cLtt(Lc,V,NB,NI)
      }
      | _ default => E
    }
  }

  -- Hoist only invariant pure .cECall from loop body spine (body may execute 0 times).
  hoistActSpine:(aAction,set[string],ref cons[(cV,cExp)],ref map[string,cV],ref integer) => aAction.
  hoistActSpine(A,Mod,Hoists,HMap,Cnt) => case A in {
    | .aSeq(Lc,L,R) =>
      .aSeq(Lc,hoistActSpine(L,Mod,Hoists,HMap,Cnt),hoistActSpine(R,Mod,Hoists,HMap,Cnt))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,hoistExp(E,Mod,.false,Hoists,HMap,Cnt))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,L,hoistExp(R,Mod,.false,Hoists,HMap,Cnt))
    | .aDo(Lc,E) => .aDo(Lc,hoistExp(E,Mod,.false,Hoists,HMap,Cnt))
    | .aValis(Lc,E) => .aValis(Lc,hoistExp(E,Mod,.false,Hoists,HMap,Cnt))
    | _ default => A
  }

  wrapALtts:(option[locn],cons[(cV,cExp)],aAction) => aAction.
  wrapALtts(_,[],Act) => Act.
  wrapALtts(Lc,[(V,E),..Rest],Act) => .aLtt(Lc,V,E,wrapALtts(Lc,Rest,Act)).

  cseExp:(cExp,map[string,cV]) => cExp.
  cseExp(E,Mp) => valof{
    if isCseable(E) && V ?= Mp[exprKey(E)] then
      valis .cVar(locOf(E),V)
    else
      valis case E in {
        | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>cseExp(A,Mp)))
        | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,cseExp(R,Mp),Ix,Tp)
        | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,cseExp(R,Mp),Ix,cseExp(V,Mp))
        | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,cseExp(Fr,Mp),Tp)
        | .cCel(Lc,X,Tp) => .cCel(Lc,cseExp(X,Mp),Tp)
        | .cGet(Lc,X,Tp) => .cGet(Lc,cseExp(X,Mp),Tp)
        | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//((A)=>cseExp(A,Mp)),Tp)
        | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,cseExp(Op,Mp),Args//((A)=>cseExp(A,Mp)),Tp)
        | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>cseExp(A,Mp)),Tp)
        | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//((A)=>cseExp(A,Mp)),Tp,cseExp(Tk,Mp))
        | .cSeq(Lc,L,R) => valof{
          NL = cseExp(L,Mp);
          Mp1 = (hasSetNthExp(L) ?? dropAllNth(Mp) || Mp);
          valis .cSeq(Lc,NL,cseExp(R,Mp1))
        }
        | .cCnj(Lc,L,R) => valof{
          NL = cseExp(L,Mp);
          Mp1 = dropCseCond((hasSetNthExp(L) ?? dropAllNth(Mp) || Mp),L);
          valis .cCnj(Lc,NL,cseExp(R,Mp1))
        }
        | .cDsj(Lc,L,R) => valof{
          NL = cseExp(L,Mp);
          Mp1 = (hasSetNthExp(L) ?? dropAllNth(Mp) || Mp);
          valis .cDsj(Lc,NL,cseExp(R,Mp1))
        }
        | .cNeg(Lc,R) => .cNeg(Lc,cseExp(R,Mp))
        | .cCnd(Lc,G,L,R) => valof{
          NG = cseExp(G,Mp);
          Mp1 = (hasSetNthExp(G) ?? dropAllNth(Mp) || Mp);
          valis .cCnd(Lc,NG,cseExp(L,dropCseCond(Mp1,G)),cseExp(R,Mp1))
        }
        | .cLtt(Lc,V,B,Inn) => valof{
          NB = cseExp(B,Mp);
          Mp0 = (hasSetNthExp(B) ?? dropAllNth(Mp) || Mp);
          Mp1 = dropCseVar(Mp0,vName(V));
          Mp2 = (isCseable(NB) && ~mentionsVar(NB,vName(V))) ?? Mp1[exprKey(NB)->V] || Mp1;
          valis .cLtt(Lc,V,NB,cseExp(Inn,Mp2))
        }
        | .cCase(Lc,G,Cs,D,Tp) =>
          .cCase(Lc,cseExp(G,Mp),Cs//((CL,P,R))=>(CL,P,cseExp(R,dropCseBound(Mp,P))),cseExp(D,Mp),Tp)
        | .cIxCase(Lc,G,Cs,D,Tp) =>
          .cIxCase(Lc,cseExp(G,Mp),Cs//((CL,P,R))=>(CL,P,cseExp(R,dropCseBound(Mp,P))),cseExp(D,Mp),Tp)
        | .cMatch(Lc,P,X) => .cMatch(Lc,P,cseExp(X,Mp))
        | .cTry(Lc,B,Tk,Ev,H,Tp) =>
          .cTry(Lc,cseExp(B,dropCseBound(Mp,Tk)),Tk,Ev,cseExp(H,dropCseBound(dropCseBound(Mp,Tk),Ev)),Tp)
        | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,cseExp(Tk,Mp),cseExp(X,Mp),Tp)
        | .cValof(Lc,A,Tp) => .cValof(Lc,cseAct(A,Mp),Tp)
        | _ default => E
      }
  }

  cseAct:(aAction,map[string,cV]) => aAction.
  cseAct(A,Mp) => case A in {
    | .aSeq(Lc,.aDefn(DLc,.cVar(VLc,V),E),R) => valof{
      NE = cseExp(E,Mp);
      Mp0 = (hasSetNthExp(E) ?? dropAllNth(Mp) || Mp);
      Mp1 = dropCseVar(Mp0,vName(V));
      Mp2 = (isCseable(NE) && ~mentionsVar(NE,vName(V))) ?? Mp1[exprKey(NE)->V] || Mp1;
      valis .aSeq(Lc,.aDefn(DLc,.cVar(VLc,V),NE),cseAct(R,Mp2))
    }
    | .aSeq(Lc,.aDefn(DLc,P,E),R) => valof{
      NE = cseExp(E,Mp);
      Mp0 = (hasSetNthExp(E) ?? dropAllNth(Mp) || Mp);
      valis .aSeq(Lc,.aDefn(DLc,P,NE),cseAct(R,dropCseBound(Mp0,P)))
    }
    | .aSeq(Lc,.aMatch(MLc,P,E),R) => valof{
      NE = cseExp(E,Mp);
      Mp0 = (hasSetNthExp(E) ?? dropAllNth(Mp) || Mp);
      valis .aSeq(Lc,.aMatch(MLc,P,NE),cseAct(R,dropCseBound(Mp0,P)))
    }
    | .aSeq(Lc,.aAsgn(ALc,.cVar(VLc,V),E),R) => valof{
      NE = cseExp(E,Mp);
      Mp0 = (hasSetNthExp(E) ?? dropAllNth(Mp) || Mp);
      valis .aSeq(Lc,.aAsgn(ALc,.cVar(VLc,V),NE),cseAct(R,dropCseVar(Mp0,vName(V))))
    }
    | .aSeq(Lc,.aSetNth(SLc,T,Ix,E),R) => valof{
      NT = cseExp(T,Mp);
      NE = cseExp(E,Mp);
      valis .aSeq(Lc,.aSetNth(SLc,NT,Ix,NE),cseAct(R,dropAllNth(Mp)))
    }
    | .aSeq(Lc,L,R) => valof{
      NL = cseAct(L,Mp);
      Mp1 = (hasSetNthAct(L) ?? dropAllNth(Mp) || Mp);
      valis .aSeq(Lc,NL,cseAct(R,Mp1))
    }
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,cseAct(Inn,Mp))
    | .aValis(Lc,E) => .aValis(Lc,cseExp(E,Mp))
    | .aDo(Lc,E) => .aDo(Lc,cseExp(E,Mp))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,cseExp(R,Mp),Ix,cseExp(V,Mp))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,cseExp(E,Mp))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,cseExp(E,Mp))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,cseExp(L,Mp),cseExp(R,Mp))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,cseExp(G,Mp),Cs//((CL,P,R))=>(CL,P,cseAct(R,dropCseBound(Mp,P))),cseAct(D,Mp))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,cseExp(G,Mp),Cs//((CL,P,R))=>(CL,P,cseAct(R,dropCseBound(Mp,P))),cseAct(D,Mp))
    | .aIftte(Lc,G,T,E) =>
      .aIftte(Lc,cseExp(G,Mp),cseAct(T,dropCseCond(Mp,G)),cseAct(E,Mp))
    | .aWhile(Lc,G,B) => valof{
      Mod = ref ([]:set[string]);
      HasSetNth = ref .false;
      collectLoopVarsExp(G,Mod,HasSetNth);
      collectLoopVarsAct(B,Mod,HasSetNth);
      LoopMp0 = dropCseMut(Mp,Mod!);
      LoopMp = (HasSetNth! ?? dropAllNth(LoopMp0) || LoopMp0);
      Hoists = ref ([]:cons[(cV,cExp)]);
      HMap = ref ([]:map[string,cV]);
      Cnt = ref 0;
      HG = hoistExp(cseExp(G,LoopMp),Mod!,~HasSetNth!,Hoists,HMap,Cnt);
      HB = hoistActSpine(cseAct(B,LoopMp),Mod!,Hoists,HMap,Cnt);
      valis wrapALtts(Lc,reverse(Hoists!),.aWhile(Lc,HG,HB))
    }
    | .aTry(Lc,B,Tk,Ev,H) =>
      .aTry(Lc,cseAct(B,dropCseBound(Mp,Tk)),Tk,Ev,cseAct(H,dropCseBound(dropCseBound(Mp,Tk),Ev)))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,cseExp(Tk,Mp),cseExp(E,Mp))
    | .aLtt(Lc,V,B,Inn) => valof{
      NB = cseExp(B,Mp);
      Mp0 = (hasSetNthExp(B) ?? dropAllNth(Mp) || Mp);
      Mp1 = dropCseVar(Mp0,vName(V));
      Mp2 = (isCseable(NB) && ~mentionsVar(NB,vName(V))) ?? Mp1[exprKey(NB)->V] || Mp1;
      valis .aLtt(Lc,V,NB,cseAct(Inn,Mp2))
    }
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,cseExp(V,Mp),cseAct(Inn,Mp))
    | _ default => A
  }
}
