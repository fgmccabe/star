star.opt{
  import star.
  import star.cmdOpts.
  import star.pkg.
  import star.uri.

  import star.compiler.bincode.
  import star.compiler.cellopt.
  import star.compiler.cse.
  import star.compiler.dce.
  import star.compiler.errors.
  import star.compiler.gencode.
  import star.compiler.impawt.
  import star.compiler.inline.
  import star.compiler.loopopt.
  import star.compiler.meta.
  import star.compiler.opts.
  import star.compiler.package.merge.
  import star.compiler.specialize.
  import star.compiler.ssa.
  import star.compiler.term.
  import star.compiler.term.repo.
  import star.compiler.unbox.

  -- Standalone optimizer tool: reads STMS .term bundles, runs optimization passes, emits STCO .co.

  public _main:(cons[string]) => integer.
  _main(Args) => valof{
    try{
      WI = ? parseUri("file:"++_cwd());
      RI = ? parseUri("file:"++_repo());
      optimization := .inlining;
      try{
	handleCmds(RI, processOptions(Args,[
	      wdOption,
	      inRepoOption,
	      repoOption,
	      showNormalizeOption,
	      traceNormalizeOption,
	      showCodegenOption,
	      optimizeLvlOption,
	      traceInlineOption
	    ],
	    defltOptions(WI,RI)))
      } catch {
	Msg do {
	  logMsg(.severe,Msg);
	  valis -99;
	}
      }
    } catch {
      .exception(Msg) do {
	logMsg(.severe,Msg);
	valis -99;
      }
    };
    valis 0
  }

  openupRepo:(uri,uri) => termRepo.
  openupRepo(RU,CU) where CRU ?= resolveUri(CU,RU) => openRepository(CRU).

  extractPkgSpec:(string) => pkg.
  extractPkgSpec(P) where Lc ?= strFind(P,":",0) => .pkg(P[0:Lc],P[Lc+1:size(P)]::version).
  extractPkgSpec(P) default => .pkg(P,.defltVersion).

  handleCmds:(uri,(compilerOptions,cons[string])) {}.
  handleCmds(DefUri,(Opts,Args)){
    InUri = case Opts.inRepo in {
      | .some(U) => U
      | .none => DefUri
    };
    OutUri = case Opts.outRepo in {
      | .some(U) => U
      | .none => InUri
    };
    InRepo = openupRepo(InUri,Opts.cwd);
    OutRepo = ref openupRepo(OutUri,Opts.cwd);
    for PArg in Args do{
      resetErrors();
      Pkg = extractPkgSpec(PArg);
      OutRepo := optPkg(Pkg,InRepo,OutRepo!);
      if ~errorFree() then{
	showMsg("$(countErrors()+countTraps()) errors found");
	_exit(1)
      }
    };
    _ = flushRepo(OutRepo!)
  }

  -- Bounded fixed-point driver over the optimization passes.
  runOptPipeline:(pkg,cons[cDefn],cons[decl],cons[cDefn],integer) => cons[cDefn].
  runOptPipeline(_,Merged,_,Defns,Iters) where Iters =< 0 => simplifyDefs(Merged,Defns).
  runOptPipeline(CPkg,Merged,AllDecls,Defns,Iters) => valof{
    D1 = simplifyDefs(Merged,Defns);
    D2 = specializeDefs(CPkg,Merged,AllDecls,D1);
    D3 = simplifyDefs(Merged,D2);
    D3b = promoteRangeLoops(CPkg,Merged,D3);
    D4 = promoteCells(D3b);
    D5 = unboxTupleDefs(D4);
    D6 = cseLicmDefs(D5);
    valis runOptPipeline(CPkg,Merged,AllDecls,D6,Iters-1)
  }

  optPkg:(pkg,termRepo,termRepo) => termRepo.
  optPkg(Pkg,InRepo,OutRepo) => valof{
    if (CPkg,ImpPkgs,AllDecls,Defns) ?= importLoweredModule(Pkg,InRepo) then{
      logMsg(.info,"Optimizing $(CPkg)");
      OptDefs = valof{
	if optimization! == .inlining then{
	  (_,RawMerged) = mergePkgs(ImpPkgs,.none,InRepo,[CPkg],[]);
	  Merged = filterInScope(Defns,AllDecls,simplifyImported(RawMerged));
	  if traceInline! then
	    showMsg("$(size(Merged)) definitions for optimization");
	  Opt0 = runOptPipeline(CPkg,Merged,AllDecls,Defns,2);
	  ExportDecls = case importPkg(CPkg,.none,InRepo) in {
	    | .some(Spec) => Spec.exports
	    | .none => AllDecls
	  };
	  Opt1 = deadCodeElim(CPkg,ExportDecls,Defns,Opt0);
	  if traceInline! then
	    showMsg("$(size(Defns)) -> $(size(Opt1)) definitions after opt + DCE");
	  valis Opt1
	} else
	  valis Defns
      };
      if showNormalize! then
	showMsg("optimized code #(dispCrProg(OptDefs))");
      validProg(OptDefs,AllDecls);
      if errorFree() then{
	Segs = compProg(CPkg,OptDefs,AllDecls);
	if showCode! then{
	  showMsg("Generated code:");
	  for Sg in Segs do showMsg("$(Sg)");
	};
	BinBytes = encodeBinPkg(CPkg,opcodeHash,ImpPkgs,Segs//assem);
	if errorFree() then
	  valis addBinPackage(OutRepo,CPkg,BinBytes)
      };
      valis OutRepo
    } else{
      reportError("cannot load lowered .term bundle for $(Pkg)",.none);
      valis OutRepo
    }
  }
}
