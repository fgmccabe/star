star.compiler.freevars{
  import star.
  import star.sets.

  import star.compiler.canon.
  import star.compiler.errors.
  import star.compiler.location.
  import star.compiler.escapes.
  import star.compiler.misc.
  import star.compiler.opts.
  import star.compiler.term.
  import star.compiler.types.

  public contract all e ~~ freevars[e] ::= {
    findFree:(e,set[canonVar]) => set[canonVar].
  }

  public implementation freevars[canon] => {
    findFree(E,Q) => freeVarsInExp(E,Q,[])
  }

  freeVarsInExp:(canon,set[canonVar],set[canonVar]) => set[canonVar].
  freeVarsInExp(Exp,Q,Fv) => case Exp in {
    | .anon(_,_) => Fv
    | .unreach(_,_) => Fv
    | .vr(Lc,Nm,Tp) where {? .var(Nm,_) in Fv ?} => Fv
    | .vr(_,Nm,_) where isEscape(Nm) => Fv
    | .vr(Lc,Nm,Tp) => ({? .var(Nm,_) in Q ?} ?? Fv\+.var(Nm,Tp) || Fv)
    | .intr(_,_) => Fv
    | .bintr(_,_) => Fv
    | .kar(_,_) => Fv
    | .flt(_,_) => Fv
    | .strng(_,_) => Fv
    | .enm(_,_,_) => Fv
    | .dot(_,Rc,_,_) => freeVarsInExp(Rc,Q,Fv)
    | .tdot(_,Rc,_,_) => freeVarsInExp(Rc,Q,Fv)
    | .mtd(_,_,_) => Fv
    | .over(_,V,_) => freeVarsInExp(V,Q,Fv)
    | .csexp(_,G,Cs,_) =>
      foldLeft((Rl,F)=>freeVarsInEqn(Rl,Q,F), freeVarsInExp(G,Q,Fv), Cs)
    | .cond(_,T,L,R) => valof{
      Q1 = Q\condVars(T,[]);
      valis freeVarsInExp(L,Q1,freeVarsInExp(R,Q,freeVarsInCond(T,Q1,Fv)))
    }
    | .apply(_,O,A,_) => freeVarsInTuple(A,Q,freeVarsInExp(O,Q,Fv))
    | .escapeCall(_,_,A,_,Tk) => freeVarsInTuple(A,Q,freeVarsInExp(Tk,Q,Fv))
    | .tple(_,Els) => freeVarsInTuple(Els,Q,Fv)
    | .match(_,P,S) where Q1 .= dropVars([P],Q) => freeVarsInExp(S,Q1,freeVarsInExp(P,Q1,Fv))
    | .conj(_,L,R) => freeVarsInCond(Exp,Q,Fv)
    | .disj(_,L,R) => freeVarsInCond(Exp,Q,Fv)
    | .neg(_,R) => freeVarsInCond(Exp,Q,Fv)
    -- Q is the set of capture candidates: the try binds the token, so drop it
    -- for the body. Each handler case binds its own error pattern.
    | .trycatch(_,B,Tk,H,_) =>
      foldLeft((Rl,F)=>freeVarsInEqn(Rl,Q,F),
	freeVarsInExp(B,dropVars([Tk],Q),Fv), H)
    | .thrw(_,Tk,E,_) => freeVarsInExp(E,Q,freeVarsInExp(Tk,Q,Fv))
    | .lambda(_,_,Rl,_) => freeVarsInEqn(Rl,Q,Fv)
    | .prc(_,_,Rl,_) => freeVarsInRule(Rl,Q,Fv)
    | .thunk(_,E,_) => freeVarsInExp(E,Q,Fv)
    | .thRef(_,E,_) => freeVarsInExp(E,Q,Fv)
    | .newSav(_,_) => Fv
    | .svGet(_,V,_) => freeVarsInExp(V,Q,Fv)
    | .svSet(_,S,V) => freeVarsInExp(S,Q,freeVarsInExp(V,Q,Fv))
    | .cell(_,V,_) => freeVarsInExp(V,Q,Fv)
    | .get(_,V,_) => freeVarsInExp(V,Q,Fv)
    | .letExp(_,D,_,E) => freeVarsInExp(E,dropDefs(D,Q),freeVarsInDefs(D,Q,Fv))
    | .letRec(Lc,D,_,E) => valof{
      QD = dropDefs(D,Q);
      valis freeVarsInExp(E,QD,freeVarsInDefs(D,QD,Fv))
    }
    | .vlof(_,A,_) => freeVarsInAct(A,Q,Fv)
    -- all three used to walk T twice and never M, so a free variable reachable
    -- only through the message expression was missed
    | .resum(_,T,M,_) => freeVarsInExp(M,Q,freeVarsInExp(T,Q,Fv))
    | .susp(_,T,M,_) => freeVarsInExp(M,Q,freeVarsInExp(T,Q,Fv))
    | .retyre(_,T,M,_) => freeVarsInExp(M,Q,freeVarsInExp(T,Q,Fv))
    | .resumThrw(_,F,Tk,E,_) =>
      freeVarsInExp(E,Q,freeVarsInExp(Tk,Q,freeVarsInExp(F,Q,Fv)))
    | _ default => valof{
      reportError("cant find free vars in $(Exp)",locOf(Exp));
      valis Fv
    }
  }

  public implementation freevars[canonAction] => {
    findFree(A,Q) => freeVarsInAct(A,Q,[])
  }

  freeVarsInAct(Ac,Q,Fv) => case Ac in {
    | .doNop(_) => Fv
    | .doSeq(_,L,R) => freeVarsInAct(R,Q,freeVarsInAct(L,Q,Fv))
    | .doLbld(_,_,A) => freeVarsInAct(A,Q,Fv)
    | .doBrk(_,_) => Fv
    | .doValis(_,E) => freeVarsInExp(E,Q,Fv)
    | .doDefn(_,P,E) where Q1 .= dropVars([P],Q) => freeVarsInExp(E,Q1,freeVarsInExp(P,Q1,Fv))
    | .doMatch(_,P,E) where Q1 .= dropVars([P],Q) =>
      freeVarsInExp(E,Q1,freeVarsInExp(P,Q1,Fv))
    | .doAssign(_,L,R) => freeVarsInExp(L,Q,freeVarsInExp(R,Q,Fv))
    | .doTry(_,L,Tk,H) =>
      foldLeft((Rl,F)=>freeVarsInRule(Rl,Q,F),
	freeVarsInAct(L,dropVars([Tk],Q),Fv), H)
    | .doThrow(_,Tk,E) => freeVarsInExp(E,Q,freeVarsInExp(Tk,Q,Fv))
    | .doIfThen(Lc,T,L,R) => valof{
      Q1 = Q\condVars(T,[]);
      valis freeVarsInAct(L,Q1,freeVarsInAct(R,Q,freeVarsInCond(T,Q1,Fv)))
    }
    | .doCase(_,G,Cs) =>
      foldLeft((Rl,F)=>freeVarsInRule(Rl,Q,F), freeVarsInExp(G,Q,Fv), Cs)
    | .doWhile(_,C,B) where Q1 .= Q\condVars(C,[]) =>
      freeVarsInAct(B,Q1,freeVarsInCond(C,Q1,Fv))
    | .doLet(_,Dfs,_,A) => valof{
      QD = dropDefs(Dfs,Q);
      valis freeVarsInAct(A,QD,freeVarsInDefs(Dfs,Q,Fv))
    }
    | .doLetRec(_,Dfs,_,A) => valof{
      QD = dropDefs(Dfs,Q);
      valis freeVarsInAct(A,QD,freeVarsInDefs(Dfs,QD,Fv))
    }
    | .doExp(_,C) => freeVarsInExp(C,Q,Fv)
    | _ default => valof{
      reportError("cant find free vars in $(Ac)",locOf(Ac));
      valis Fv
    }
  }

  freeVarsInTuple(Els,Q,Fv) =>
    foldRight((E,F)=>freeVarsInExp(E,Q,F),Fv,Els).

  freeVarsInCond:(canon,set[canonVar],set[canonVar]) => set[canonVar].
  freeVarsInCond(.cond(_,T,L,R),Q,Fv) =>
    freeVarsInCond(T,Q,freeVarsInExp(L,Q,freeVarsInExp(R,Q,Fv))).
  freeVarsInCond(.match(_,P,S),Q,Fv) =>
    freeVarsInExp(P,Q,freeVarsInExp(S,Q,Fv)).
  freeVarsInCond(.conj(Lc,L,R),Q,Fv) =>
    freeVarsInCond(L,Q,freeVarsInCond(R,Q,Fv)).
  freeVarsInCond(.disj(Lc,L,R),Q,Fv) =>
    freeVarsInCond(L,Q,freeVarsInCond(R,Q,Fv)).
  freeVarsInCond(.neg(Lc,R),Q,Fv) => freeVarsInCond(R,Q,Fv).
  freeVarsInCond(T,Q,Fv) => freeVarsInExp(T,Q,Fv).

  public freeVarsInEqn:(eqn,set[canonVar],set[canonVar])=>set[canonVar].
  freeVarsInEqn(.eqn(_,Ptns,.none,Exp),Q,Fv) => valof{
    Q1 = dropVars(Ptns,Q);
    valis freeVarsInExp(Exp,Q1,freeVarsInTuple(Ptns,Q1,Fv))
  }
  freeVarsInEqn(.eqn(_,Ptns,.some(Wh),Exp),Q,Fv) =>valof{
    Q1 = (Q\ptnTplVars(Ptns,[],Fv))\condVars(Wh,[]);
    valis freeVarsInExp(Exp,Q1,freeVarsInTuple(Ptns,Q1,freeVarsInCond(Wh,Q1,Fv)))
  }

  public freeVarsInRule:(prle,set[canonVar],set[canonVar])=>set[canonVar].
  freeVarsInRule(.prle(_,Ptns,.none,Act),Q,Fv) => valof{
    Q1 = dropVars(Ptns,Q);
    valis freeVarsInAct(Act,Q1,freeVarsInTuple(Ptns,Q1,Fv))
  }
  freeVarsInRule(.prle(_,Ptns,.some(Wh),Act),Q,Fv) =>valof{
    Q1 = (Q\ptnTplVars(Ptns,[],Fv))\condVars(Wh,[]);
    valis freeVarsInAct(Act,Q1,freeVarsInTuple(Ptns,Q1,Fv))
  }

  public freeVarsInGroup:(cons[canonDef],set[canonVar])=>set[canonVar].
  freeVarsInGroup(Defs,Q) => let{
    QD = dropDefs(Defs,Q)
  } in foldLeft((D,F)=>freeVarsInDef(D,QD,F),[],Defs).

  freeVarsInLetRec:(cons[canonDef],canon,set[canonVar])=>set[canonVar].
  freeVarsInLetRec(Defs,Bnd,Q) => let{
    QD = dropDefs(Defs,Q)
  } in foldLeft((D,F)=>freeVarsInDef(D,QD,F),
    freeVarsInExp(Bnd,QD,[]),Defs).

  freeVarsInLetGroup:(cons[canonDef],canon,set[canonVar])=>set[canonVar].
  freeVarsInLetGroup(Defs,Bnd,Q) =>let{
    QD = dropDefs(Defs,Q)
  } in foldLeft((D,F)=>freeVarsInDef(D,Q,F),freeVarsInExp(Bnd,QD,[]),Defs).

  freeVarsInDef:(canonDef,set[canonVar],set[canonVar])=>set[canonVar].
  freeVarsInDef(.funDef(_,_,Rls,_,_),Q,Fv) =>
    foldRight((Rl,F)=>freeVarsInEqn(Rl,Q,F),Fv,Rls).
  freeVarsInDef(.prcDef(_,_,Rls,_,_),Q,Fv) =>
    foldRight((Rl,F)=>freeVarsInRule(Rl,Q,F),Fv,Rls).
  freeVarsInDef(.varDef(_,_,_,E,_,_),Q,Fv) => freeVarsInExp(E,Q,Fv).
  freeVarsInDef(.implDef(_,_,_,Val,_,_),Q,Fv) => freeVarsInExp(Val,Q,Fv).
  freeVarsInDef(_,_,Fv) default => Fv.

  freeVarsInDefs:(cons[canonDef],set[canonVar],set[canonVar])=>set[canonVar].
  freeVarsInDefs(Defs,Q,Fv)=>foldRight((D,F)=>freeVarsInDef(D,Q,F),Fv,Defs).

  dropVars:(cons[canon],set[canonVar]) => set[canonVar].
  dropVars(Ptns,Q) => Q\ ptnTplVars(Ptns,[],[]).

  dropDefs:(cons[canonDef],set[canonVar])=>set[canonVar].
  dropDefs(Defs,Q) => foldRight(dropDef,Q,Defs).

  dropDef(.funDef(_,Nm,_,_,Tp),Q) => Q\-.var(Nm,Tp).
  dropDef(.varDef(_,Nm,_,_,_,Tp),Q) => Q\-.var(Nm,Tp).
  dropDef(.implDef(_,Nm,_,_,_,Tp),Q) => Q\-.var(Nm,Tp).
  dropDef(_,Q) => Q.

  public condVars:(canon,set[canonVar]) => set[canonVar].
  condVars(.cond(_,T,L,R),Vrs) => condVars(L,condVars(T,Vrs))/\ condVars(R,Vrs).
  condVars(.tple(_,Els),Vrs) =>
    foldRight((E,F)=>condVars(E,F),Vrs,Els).
  condVars(.match(_,P,S),Vrs) => ptnVars(P,Vrs,[]).
  condVars(.conj(Lc,L,R),Vrs) => condVars(R,condVars(L,Vrs)).
  condVars(.disj(Lc,L,R),Vrs) => condVars(L,Vrs)/\condVars(R,Vrs).
  condVars(.neg(Lc,R),Vrs) => Vrs.
  condVars(_,Vrs) default => Vrs.

  public ptnVars:(canon,set[canonVar],set[canonVar]) => set[canonVar].
  ptnVars(Exp,Q,Fv) => case Exp in {
    | .vr(Lc,Nm,Tp) =>
      {? .var(Nm,_) in Q || .var(Nm,_) in Fv ?} ?? Q || Q\+.var(Nm,Tp)
    | .anon(_,_) => Q
    | .intr(_,_) => Q
    | .flt(_,_) => Q
    | .kar(_,_) => Q
    | .strng(_,_) => Q
    | .enm(_,_,_) => Q
    | .svGet(_,E,_) => ptnVars(E,Q,Fv)
    | .svSet(_,E,V) => ptnVars(V,Q,ptnVars(E,Q,Fv))
    | .newSav(_,_) => Q
    | .mtd(_,_,_) => Q
    | .over(_,V,_) => ptnVars(V,Q,Fv)
    | .cond(_,T,L,R) => ptnVars(L,ptnVars(T,Q,Fv),Fv)/\ ptnVars(R,Q,Fv)
    | .apply(_,O,A,_) => ptnTplVars(A,Q,Fv)
    | .escapeCall(_,_,A,_,_) => ptnTplVars(A,Q,Fv)
    | .tple(_,Els) => ptnTplVars(Els,Q,Fv)
    | .match(_,P,S) => ptnVars(P,Q,Fv)
    | .conj(Lc,L,R) => ptnVars(R,ptnVars(L,Q,Fv),Fv)
    | .disj(Lc,L,R) => ptnVars(L,Q,Fv)/\ptnVars(R,Q,Fv)
    | .neg(Lc,R) => Q
    | .lambda(_,_,_,_) => Q
    | .letExp(_,B,_,E) => Q
    | .letRec(_,B,_,E) => Q
  }

  public ptnTplVars:(cons[canon],set[canonVar],set[canonVar])=>set[canonVar].
  ptnTplVars(Els,Q,Fv) => foldRight((E,F)=>ptnVars(E,F,Fv),Q,Els).

  -- Variables that might be introduced in an action
  public actnVars:(canonAction,set[canonVar]) => set[canonVar].
  actnVars(Ac,Q) => case Ac in {
    | .doDefn(_,P,_) => ptnVars(P,Q,[])
    | .doMatch(_,P,_) => ptnVars(P,Q,[])
    | .doSeq(_,L,R) => actnVars(R,actnVars(L,Q))
    | _ default => Q
  }
}
