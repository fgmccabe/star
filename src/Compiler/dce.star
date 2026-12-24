star.compiler.dce{
  import star.
  import star.pkg.

  import star.compiler.meta.
  import star.compiler.term.

  -- Private dead-code elimination rooted at exported declarations and entry points.
  -- Also preserves helpers reachable from exports in OrigDefns so separate compilation
  -- remains sound when downstream packages inline from the unoptimized .term bundle.
  public deadCodeElim:(pkg,cons[decl],cons[cDefn],cons[cDefn]) => cons[cDefn].
  deadCodeElim(Pkg,ExportDecls,OrigDefns,Defns) => valof{
    Live = findLive(Pkg,ExportDecls,Defns);
    OrigLive = findLive(Pkg,ExportDecls,OrigDefns);
    Keep = Live \/ OrigLive;
    valis (Defns ^/ ((D)=>keepDef(D,Keep)))
  }

  findLive:(pkg,cons[decl],cons[cDefn]) => set[string].
  findLive(Pkg,ExportDecls,Defns) => valof{
    DefMap = foldLeft(indexDef,([]:map[string,cDefn]),Defns);
    Roots = collectRoots(Pkg,ExportDecls,Defns);
    Live = ref ([]:set[string]);
    Work = ref (Roots//((X)=>X));
    while [Nm,..Rest] .= Work! do {
      Work := Rest;
      if ~(Nm .<. Live!) then {
        Live := (Live!) \+ Nm;
        if Df ?= DefMap[Nm] then {
          for Ref in defRefsOf(Df) do {
            if ~(Ref .<. Live!) then
              Work := [Ref,..Work!];
          }
        }
      }
    };
    valis Live!
  }

  indexDef:(cDefn,map[string,cDefn]) => map[string,cDefn].
  indexDef(D,Mp) => case D in {
    | .fnDef(_,Nm,_,_,_) => Mp[Nm->D]
    | .prDef(_,Nm,_,_,_) => Mp[Nm->D]
    | .glDef(_,Nm,_,_) => Mp[Nm->D]
    | _ default => Mp
  }

  keepDef:(cDefn,set[string]) => boolean.
  keepDef(D,Live) => case D in {
    | .fnDef(_,Nm,_,_,_) => Nm .<. Live
    | .prDef(_,Nm,_,_,_) => Nm .<. Live
    | .glDef(_,Nm,_,_) => Nm .<. Live
    | .tpDef(_,_,_,_) => .true
    | .lblDef(_,_,_,_) => .true
  }

  collectRoots:(pkg,cons[decl],cons[cDefn]) => cons[string].
  collectRoots(Pkg,ExportDecls,Defns) => valof{
    PNm = pkgName(Pkg);
    Roots = ref ([PNm++"@_main", PNm++"@main", "_main", "main"]:cons[string]);
    for D in ExportDecls do {
      case D in {
        | .funDec(_,_,Nm,_) do Roots := [Nm, Nm++"^",..Roots!]
        | .varDec(_,_,Nm,_) do Roots := [Nm, Nm++"^",..Roots!]
        | .cnsDec(_,_,Nm,_,_) do Roots := [Nm, Nm++"^",..Roots!]
        | .implDec(_,_,Nm,_) do Roots := [Nm, Nm++"^",..Roots!]
        | .accDec(_,_,_,Nm,_,_) do Roots := [Nm, Nm++"^",..Roots!]
        | .updDec(_,_,_,Nm,_,_) do Roots := [Nm, Nm++"^",..Roots!]
        | _ do {}
      }
    };
    -- Preserve globals whose initializers may have side effects.
    for D in Defns do {
      case D in {
        | .glDef(_,Nm,_,E) where ~isPureVal(E) do Roots := [Nm,..Roots!]
        | _ do {}
      }
    };
    valis Roots!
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

  -- Collect all symbol names that could refer to a top-level definition.
  refAlg:(ref set[string]) => treeAlgebra[(),(),()].
  refAlg(Refs) => let{.
    add(Nm) => valof{
      Refs := (Refs!) \+ Nm;
      valis ()
    }.
    drop:all t ~~ (t) => ().
    drop(_) => ().
    noop = ().
    alg:treeAlgebra[(),(),()].
    alg = treeAlgebra{
      onVoid(_,_) => noop.
      onAnon(_,_,_) => noop.
      onUnrch(_,_,_) => noop.
      onVar(_,_,.cV(Nm,_)) => add(Nm).
      onCel(_,_,_,_) => noop.
      onGet(_,_,_,_) => noop.
      onInt(_,_,_) => noop.
      onChar(_,_,_) => noop.
      onBig(_,_,_) => noop.
      onFlt(_,_,_) => noop.
      onString(_,_,_) => noop.
      onTerm(_,_,Nm,_,_) => add(Nm).
      onNth(_,_,_,_,_) => noop.
      onSetNth(_,_,_,_,_) => noop.
      onClos(_,_,Nm,_,_,_) => add(Nm).
      onSv(_,_,_) => noop.
      onSvDrf(_,_,_,_) => noop.
      onSvSet(_,_,_,_) => noop.
      onCall(_,_,Nm,_,_) => add(Nm).
      onOCall(_,_,_,_,_) => noop.
      onECall(_,_,_,_,_) => noop.
      onXECall(_,_,_,_,_,_) => noop.
      onSeq(_,_,_,_) => noop.
      onCnj(_,_,_,_) => noop.
      onDsj(_,_,_,_) => noop.
      onNeg(_,_,_) => noop.
      onCnd(_,_,_,_,_) => noop.
      onLtt(_,_,_,_,_) => noop.
      onCase(_,_,_,Cs,_,_) => valof{
        for (_,Ptn,Rep) in Cs do {
          drop(foldExp(Ptn,(),alg));
          drop(foldExp(Rep,(),alg));
        };
        valis noop
      }.
      onIxCase(_,_,_,Cs,_,_) => valof{
        for (_,Ptn,Rep) in Cs do {
          drop(foldExp(Ptn,(),alg));
          drop(foldExp(Rep,(),alg));
        };
        valis noop
      }.
      onMatch(_,_,_,_) => noop.
      onResum(_,_,_,_,_) => noop.
      onSusp(_,_,_,_,_) => noop.
      onVarNme(_,_,_,_,_) => noop.
      onAbort(_,_,_) => noop.
      onTry(_,_,_,_,_,_,_) => noop.
      onThrw(_,_,_,_,_) => noop.
      onValof(_,_,_,_) => noop.

      onANop(_,_) => noop.
      onASeq(_,_,_,_) => noop.
      onALbld(_,_,_,_) => noop.
      onABreak(_,_,_) => noop.
      onAValis(_,_,_) => noop.
      onADo(_,_,_) => noop.
      onASetNth(_,_,_,_,_) => noop.
      onADefn(_,_,_,_) => noop.
      onAMatch(_,_,_,_) => noop.
      onAAsgn(_,_,_,_) => noop.
      onACase(_,_,_,Cs,_) => valof{
        for (_,Ptn,Rep) in Cs do {
          drop(foldExp(Ptn,(),alg));
          drop(foldAct(Rep,(),alg));
        };
        valis noop
      }.
      onAIxCase(_,_,_,Cs,_) => valof{
        for (_,Ptn,Rep) in Cs do {
          drop(foldExp(Ptn,(),alg));
          drop(foldAct(Rep,(),alg));
        };
        valis noop
      }.
      onAIftte(_,_,_,_,_) => noop.
      onAWhile(_,_,_,_) => noop.
      onATry(_,_,_,_,_,_) => noop.
      onAThrw(_,_,_,_) => noop.
      onALtt(_,_,_,_,_) => noop.
      onAVarNme(_,_,_,_,_) => noop.
      onAAbort(_,_,_) => noop.

      extendLtt(Nv,_) => Nv.
      onRaw(_,_) => .none.
      onARaw(_,_) => .none.
    }.
  .} in alg.

  defRefsOf:(cDefn) => set[string].
  defRefsOf(D) => valof{
    Refs = ref ([]:set[string]);
    Alg = refAlg(Refs);
    case D in {
      | .fnDef(_,_,_,_,E) do _ = foldExp(E,(),Alg)
      | .prDef(_,_,_,_,A) do _ = foldAct(A,(),Alg)
      | .glDef(_,_,_,E) do _ = foldExp(E,(),Alg)
      | _ do {}
    };
    valis Refs!
  }
}
