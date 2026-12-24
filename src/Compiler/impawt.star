star.compiler.impawt{
  import star.

  import star.pkg.
  import star.repo.

  import star.compiler.term.repo.
  import star.compiler.bindata.
  import star.compiler.canon.
  import star.compiler.decode.
  import star.compiler.encode.
  import star.compiler.errors.
  import star.compiler.location.
  import star.compiler.misc.
  import star.compiler.meta.
  import star.compiler.data.
  import star.compiler.term.
  import star.compiler.types.

  public importAll:all r ~~ repo[r]|=
    (cons[importSpec],r,cons[importSpec], cons[decl]) => (cons[importSpec],cons[decl]).
  importAll([],_,Imported,Decls) => (Imported,Decls).
  importAll([.pkgImp(Lc,Viz,Pkg),..Imports],Repo,Imported,Decls) => valof{
    if {? .pkgImp(_,_,Pkg) in Imported ?} then
      valis importAll(Imports,Repo,Imported,Decls)
    else if P ?= importPkg(Pkg,Lc,Repo) then{
      valis importAll(Imports++publicImports(P.imports),Repo,[.pkgImp(Lc,Viz,Pkg),..Imported],
	P.exports++Decls)
    }
    else {
      reportError("cannot import $(Pkg)",Lc);
      valis (Imports,Decls)
    }
  }

  publicImports:(cons[importSpec]) => cons[importSpec].
  publicImports(Imps) => (Imps ^/ ((.pkgImp(_,Vis,_)) => Vis>=.transItive)).

  public importPkg:all r ~~ repo[r] |= (pkg,option[locn],r) => option[pkgSpec].
  importPkg(Pkg,Lc,Repo) where Sig ?= pkgSignature(Repo,Pkg) =>
    pickupPkgSpec(Sig,Lc).
  importPkg(Pkg,Lc,_) default => .none.

  pickupPkgSpec:(string,option[locn]) => option[pkgSpec].
  pickupPkgSpec(Txt,Lc) => valof{
    try{
      if (.term(_,[Pk,.term(_,Imps),.term(_,Ds)]),_).=decodeTerm(Txt::cons[char]) then{
	try{
	  Pkg = ? pickupPkg(Pk);
	  Imports = pickupImports(Imps,Lc);
	  Decls = pickupDeclarations(Ds,Lc);
	  valis .some(pkgSpec{pkg=Pkg. imports=Imports. exports=Decls})
	} catch {
	  (_:exception) do {
	    reportError("could not decode package spec",Lc);
	    valis .none
	  }
	}
      } else {
	reportError("could not decode package spec",Lc);
	valis .none
      }
    } catch {
      .exception(Msg) do {
	reportError("could not decode package spec, due to [#(Msg)]",Lc);
	valis .none
      }
    }
  }

  public pickupPkg:(data) => option[pkg].
  pickupPkg(.term("pkg",[.strg(Nm),V])) where Ver?=pickupVersion(V) =>
    .some(.pkg(Nm,Ver)).
  pickupPkg(_) default => .none.

  pickupVersion:(data)=>option[version].
  pickupVersion(.symb(.tLbl("*",0))) => .some(.defltVersion).
  pickupVersion(.strg(V)) => .some(.vers(V)).
  pickupVersion(_) default => .none.

  pickupViz:(data)=>option[visibility].
  pickupViz(.strg("private")) => .some(.priVate).
  pickupViz(.strg("public")) => .some(.pUblic).
  pickupViz(.strg("transitive")) => .some(.transItive).
  pickupViz(.symb(.tLbl("private",0))) => .some(.priVate).
  pickupViz(.symb(.tLbl("public",0))) => .some(.pUblic).
  pickupViz(.symb(.tLbl("transitive",0))) => .some(.transItive).
  pickupViz(_) default => .none.

  pickupImports:(cons[data],option[locn]) => cons[importSpec].
  pickupImports(Trms,Lc) => let{.
    pickupImps([],Imx) => Imx.
    pickupImps([.term(O,[V,P]),..Imps],Imx) => valof{
      if Pkg?=pickupPkg(P) && Vz ?= pickupViz(V) then
	valis pickupImps(Imps,[.pkgImp(Lc,Vz,Pkg),..Imx])
      else{
	reportError("Ignoring invalid pkg import spec $(.term(O,[V,P]))",Lc);
	valis pickupImps(Imps,Imx)
      }
    }
  .} in pickupImps(Trms,[]).

  public pickupDeclarations:(cons[data],option[locn])=>cons[decl].
  pickupDeclarations([],_Lc) => [].
  pickupDeclarations([T,..Ts],Lc) => (
    D ?= pickupDeclaration(T,Lc) ??
      [D,..pickupDeclarations(Ts,Lc)] ||
      pickupDeclarations(Ts,Lc)).

  pickupDeclaration:(data,option[locn])=>option[decl].
  pickupDeclaration(.term("imp",[.strg(Nm),.strg(FNm),Sig]),Lc) =>
    .some(.implDec(Lc,Nm,FNm,decodeSig(Sig))).
  pickupDeclaration(.term("acc",
      [Sig,.strg(Fld),.strg(FNm),Idx,AccSig]),Lc) => valof{
    Tp = decodeSig(Sig);
    AccTp = decodeSig(AccSig);
    valis .some(.accDec(Lc,Tp,Fld,FNm,decodeIndex(Idx),AccTp))
  }
  pickupDeclaration(.term("upd",
      [.strg(Sig),.strg(Fld),.strg(FNm),Idx,.strg(AccSig)]),Lc) => valof{
    Tp = decodeSignature(Sig);
    AccTp = decodeSignature(AccSig);
    valis .some(.updDec(Lc,Tp,Fld,FNm,decodeIndex(Idx),AccTp))
  }.
  pickupDeclaration(.term("con",[.strg(Nm),.strg(CnNm),.strg(Sig)]),Lc) =>
    .some(.conDec(Lc,Nm,CnNm,decodeTypeRuleSignature(Sig))).
  pickupDeclaration(.term("tpe",[.strg(Nm),.strg(TSig),.strg(RSig),.term(_,Els)]),Lc) => valof{
    Tp = decodeSignature(TSig);
    RlTp = decodeTypeRuleSignature(RSig);
    Map = decodeIndexMap(Els);
    valis .some(.tpeDec(Lc,Nm,Tp,RlTp,Map))
  }
  pickupDeclaration(.term("var",[.strg(Nm),.strg(FlNm),.strg(Sig)]),Lc) =>
    .some(.varDec(Lc,Nm,FlNm,decodeSignature(Sig))).

  pickupDeclaration(.term("fun",[.strg(Nm),.strg(FlNm),.strg(Sig)]),Lc) =>
    .some(.funDec(Lc,Nm,FlNm,decodeSignature(Sig))).
  pickupDeclaration(.term("cns",[.strg(Nm),.strg(FlNm),.intgr(Ix),.strg(Sig)]),Lc) =>
    .some(.cnsDec(Lc,Nm,FlNm,Ix,decodeSignature(Sig))).
  pickupDeclaration(T,Lc) => valof{
    reportError("invalid declaration",Lc);
    valis .none
  }

  decodeIndex(.symb(.tLbl("none",0))) => .none.
  decodeIndex(.term("some",[.intgr(Ix)])) => .some(Ix).

  decodeIndexMap(Els) => foldLeft((.term(_,[.symb(Lbl),.intgr(Ix)]),Mp) => Mp[Lbl->Ix],[],Els).

  thawDefnList:raises exception |= (cons[data]) => cons[cDefn].
  thawDefnList([]) => [].
  thawDefnList([D,..Ds]) => [thawDefn(D),..thawDefnList(Ds)].

  pickupPkgs:(cons[data]) => option[cons[pkg]].
  pickupPkgs([]) => .some([]).
  pickupPkgs([P,..Ps]) where Pk ?= pickupPkg(P) && Rest ?= pickupPkgs(Ps) => .some([Pk,..Rest]).
  pickupPkgs(_) default => .none.

  public importLoweredModule:(pkg,termRepo) => option[(pkg,cons[pkg],cons[decl],cons[cDefn])].
  importLoweredModule(Pkg,R) => valof{
    try{
      if Bytes ?= packageBinLowered(R,Pkg) then{
	D = decodeMessage(Bytes);
	if .term("module",[PkT,.term(_,ImpT),.term(_,DclT),.term(_,DefT)]) .= D &&
	    Pk ?= pickupPkg(PkT) && compatiblePkg(Pkg,Pk) &&
	    Imps ?= pickupPkgs(ImpT) then{
	  valis .some((Pk,Imps,pickupDeclarations(DclT,.none),thawDefnList(DefT)))
	}
      }
    } catch {
      (_:exception) do { valis .none }
    };
    valis .none
  }

  public importLowered:(pkg,termRepo) => option[cons[cDefn]].
  importLowered(Pkg,R) where (_,_,_,Defs) ?= importLoweredModule(Pkg,R) => .some(Defs).
  importLowered(_,_) default => .none.
}
