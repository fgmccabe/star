star.compiler.term.repo{
  import star.
  import star.file.
  import star.log.
  import star.pkg.
  import star.repo.
  import star.repo.manifest.
  import star.uri.
  import star.resources.
  import star.compiler.bindata.
  import star.compiler.errors.
  import star.compiler.misc.
  import star.compiler.data.

  public termRepo ::= .repo(uri,manifest).

  public openRepository:(uri) => termRepo.
  openRepository(Root) where
      ManUri ?= parseUri("manifest") &&
      MU ?= resolveUri(Root,ManUri) &&
      Man ?= readManifest(MU) => .repo(Root,Man).
  openRepository(Root) => .repo(Root,.man([])).

  public implementation repo[termRepo] => {
    pkgSignature(.repo(_,Man),Pkg) => locateInManifest(Man,Pkg,"signature").

    hasCode(.repo(Root,Man),Pkg) where
	U ?= locateInManifest(Man,Pkg,"code") &&
	Uri ?= parseUri(U) &&
	RU ?= resolveUri(Root,Uri)  => getResource(RU).
    hasCode(_,_) default => .none.
  }

  public flushRepo:(termRepo)=>termRepo.
  flushRepo(.repo(Root,Man)) => valof{
    if MU ?= parseUri("manifest") && RepoUri ?= resolveUri(Root,MU) then{
      flushManifest(RepoUri,Man)
    };
    valis .repo(Root,Man);
  }

  public addToRepo:(termRepo,pkg,string,string) => termRepo.
  addToRepo(.repo(Root,Man),.pkg(Pk,Vr),Kind,Text) => valof{
    Ext = extensionMapping(Kind);
    Fn = "#(Pk).#(Vr::string)#(Ext)";
    try{
      FU = ? resolveUri(Root,Fn::uri);
      putResource(FU,Text);
      valis flushRepo(.repo(Root,addToManifest(Man,.pkg(Pk,Vr),Kind,Fn)))
    } catch {
      (_:exception) do {
	showMsg("cannot resolve #(Fn)");
	valis .repo(Root,Man)
      }
    }
  }

  public addSigToRepo:(termRepo,pkg,string) => termRepo.
  addSigToRepo(.repo(Root,Man),Pk,Sig) =>
    flushRepo(.repo(Root,addToManifest(Man,Pk,"signature",Sig))).

  public packageCodeOk:(termRepo,pkg) => boolean.
  packageCodeOk(Repo,Pkg) where
      (SrcFile,CodeFile) ?= packageCode(Repo,Pkg) =>
    resourcePresent(CodeFile) &&
    resourcePresent(SrcFile) &&
        newerRsrc(CodeFile,SrcFile).
  packageCodeOk(_,_) default => .false.

  public pkgOkInRepo:(termRepo,pkg,cons[pkg])=>boolean.
  pkgOkInRepo(Repo,Pkg,Deps) => valof{
    if (SrcUri,CodeUri) ?= packageCode(Repo,Pkg)&&newerRsrc(CodeUri,SrcUri) then{
      for P in Deps do{
	if (_,PCode) ?= packageCode(Repo,P) then{
	  if newerRsrc(PCode,CodeUri) then
	    valis .false
	}
      };
      valis .true
    }
    else
    valis .false
  }

  public packageCode:(termRepo,pkg) => option[(uri,uri)].
  packageCode(.repo(Root,Man),Pkg) where
      U ?= locateInManifest(Man,Pkg,"code") &&
      S ?= locateInManifest(Man,Pkg,"source") &&
      CU ?= parseUri(U) &&
      CodeFile ?= resolveUri(Root,CU) &&
      SU ?= parseUri(S) &&
      SrcFile ?= resolveUri(Root,SU) => .some((SrcFile,CodeFile)).
  packageCode(_,_) default => .none.

  public addPackage:(termRepo,pkg,string) => termRepo.
  addPackage(Repo,Pkg,Text) => addToRepo(Repo,Pkg,"code",Text).

  public addBinPackage:(termRepo,pkg,cons[integer]) => termRepo.
  addBinPackage(.repo(Root,Man),.pkg(Pk,Vr),Bytes) => valof{
    Fn = "#(Pk).#(Vr::string).co";
    try{
      FU = ? resolveUri(Root,Fn::uri);
      if putBytesFile(getUriPath(FU),Bytes) then {
	valis flushRepo(.repo(Root,addToManifest(Man,.pkg(Pk,Vr),"code",Fn)))
      } else {
	valis .repo(Root,Man)
      }
    } catch {
      (_:exception) do {
	reportError("cannot resolve #(Fn)",.none);
	valis .repo(Root,Man)
      }
    }
  }

  putBytesFile:(string,cons[integer]) => boolean.
  putBytesFile(Fn,Bytes) => valof{
    try{
      Ch = _openOutFile(Fn,pickEncoding(.rawEncoding));
      try{
	_outbytes(Ch,Bytes);
	_close(Ch);
	valis .true
      } catch {
	(Err:errorCode) do {
	  try{ _close(Ch) } catch { (_:errorCode) do {} };
	  reportError("cannot write binary package #(Fn) ($(Err))",.none);
	  valis .false
	}
      }
    } catch {
      (Err:errorCode) do {
	reportError("cannot open binary package #(Fn) ($(Err))",.none);
	valis .false
      }
    }
  }

  readBytesFile:(string) => option[cons[integer]].
  readBytesFile(Fn) => valof{
    try{
      Ch = _openInFile(Fn,pickEncoding(.rawEncoding));
      Rev = ref ([]:cons[integer]);
      try{
	while .true do {
	  B = _inbyte(Ch);
	  Rev := [B,..Rev!];
	};
	valis .none
      } catch {
	(.eEOF) do {
	  try{ _close(Ch) } catch { (_:errorCode) do {} };
	  valis .some(reverse(Rev!))
	}
	| (_:errorCode) do {
	  try{ _close(Ch) } catch { (_:errorCode) do {} };
	  valis .none
	}
      }
    } catch {
      (_:errorCode) do {
	valis .none
      }
    }
  }

  public addSource:(termRepo,pkg,string) => termRepo.
  addSource(.repo(Root,Man),Pkg,Nm) => .repo(Root,addToManifest(Man,Pkg,"source",Nm)).

  public addLoweredSource:(termRepo,pkg,string) => termRepo.
  addLoweredSource(Repo,Pkg,Text) => addToRepo(Repo,Pkg,"term",Text).

  public addBinLowered:(termRepo,pkg,cons[integer]) => termRepo.
  addBinLowered(.repo(Root,Man),.pkg(Pk,Vr),Bytes) => valof{
    Fn = "#(Pk).#(Vr::string).term";
    try{
      FU = ? resolveUri(Root,Fn::uri);
      if putBytesFile(getUriPath(FU),Bytes) then {
	valis flushRepo(.repo(Root,addToManifest(Man,.pkg(Pk,Vr),"term",Fn)))
      } else {
	valis .repo(Root,Man)
      }
    } catch {
      (_:exception) do {
	reportError("cannot resolve #(Fn)",.none);
	valis .repo(Root,Man)
      }
    }
  }

  public packageLowered:(termRepo,pkg) => option[string].
  packageLowered(.repo(Root,Man),Pkg) => valof{
    if U?=locateInManifest(Man,Pkg,"term") && CU ?= parseUri(U) &&
	LoweredFile ?= resolveUri(Root,CU) then{
	  valis getResource(LoweredFile)
	} else
    valis .none
  }

  public packageBinLowered:(termRepo,pkg) => option[cons[integer]].
  packageBinLowered(.repo(Root,Man),Pkg) => valof{
    if U?=locateInManifest(Man,Pkg,"term") && CU ?= parseUri(U) &&
	LoweredFile ?= resolveUri(Root,CU) then{
	  valis readBytesFile(getUriPath(LoweredFile))
	} else
    valis .none
  }

  extensionMapping:(string) => string.
  extensionMapping("source") => ".star".
  extensionMapping("term") => ".term".
  extensionMapping("code") => ".co".

  public implementation display[termRepo] => {
    disp(.repo(Root,Man)) => "file repo rooted at $(Root)\nmanifest:$(Man)".
  }

  flushManifest(Url,Man){
    Fn = getUriPath(Url);
    Bytes = encodeBinManifest(Man);
    _ = putBytesFile(Fn,Bytes);
  }

  readManifest(Url) => valof{
    Fn = getUriPath(Url);
    if filePresent(Fn) then {
      if Raw ?= readBytesFile(Fn) then {
	try{
	  valis .some(decodeBinManifest(Raw))
	} catch {
	  (.exception(M)) do {
	    logMsg(.severe,"Cannot parse binary manifest: #(M)");
	    valis .none
	  }
	}
      }
    };
    valis .none
  }

  -- STMN binary manifest format v1 using shared bindata container and DATA encoding.
  encodeBinManifest:(manifest) => cons[integer].
  encodeBinManifest(.man(Pkgs)) => valof{
    Bt = newBinTables();
    DataBuf = newBuf();
    SigBody = newBuf();
    SigCnt = ref 0;

    PkgTerms = ref ([]:cons[data]);
    for (PkgNm -> .pEntry(_, Vers)) in Pkgs do {
      PkgIdx = internStr(Bt, PkgNm);
      VerTerms = ref ([]:cons[data]);
      for (Ver, .mInfo(_, Info)) in Vers do {
	VerStr = Ver::string;
	VerIdx = internStr(Bt, VerStr);
	Pairs = ref ([]:cons[data]);
	for (K -> V) in Info do {
	  if K == "signature" then {
	    pushULeb(SigBody, PkgIdx);
	    pushULeb(SigBody, VerIdx);
	    pushUtf8(SigBody, V);
	    SigCnt := SigCnt! + 1;
	  } else {
	    Pairs := [.term("()2", [.strg(K), .strg(V)]),..Pairs!];
	  }
	};
	VerTerms := [.term("()2", [.strg(VerStr), .term("[]", reverse(Pairs!))]),..VerTerms!];
      };
      PkgTerms := [.term("()2", [.strg(PkgNm), .term("[]", reverse(VerTerms!))]),..PkgTerms!];
    };

    encodeDataVal(Bt, DataBuf, .term("[]", reverse(PkgTerms!)));
    StrSec = emitStringsSec(Bt);

    Out = newBuf();
    SecCnt = (SigCnt! > 0) ?? 3 || 2;
    pushHeader(Out, [0x53,0x54,0x4d,0x4e], 0, SecCnt);
    wrapSection(Out, secStrings, StrSec);
    wrapSection(Out, secData, DataBuf);
    if SigCnt! > 0 then {
      SigSec = newBuf();
      pushULeb(SigSec, SigCnt!);
      appendRev(reverse(SigBody.rev!), SigSec);
      wrapSection(Out, secManSignatures, SigSec);
    };
    valis bufBytes(Out)
  }

  decodeBinManifest:raises exception |= (cons[integer]) => manifest.
  decodeBinManifest(Bytes) => valof{
    (_, SecCnt, In0) = rdHeader(Bytes, [0x53,0x54,0x4d,0x4e]);
    Strs = ref ({}:map[integer,string]);
    Lbls = ref ({}:map[integer,(integer,integer,integer)]);
    PkgData = ref (.term("[]", []):data);
    HasData = ref .false;
    Sigs = ref ({}:map[(string,string),string]);
    Cur = ref In0;
    SIx = ref 0;

    while SIx! < SecCnt do {
      (SecId, R1) = rdU8(Cur!);
      (SecLen, R2) = rdULeb(R1);
      NextSec = rdSkipN(R2, SecLen);
      if SecId == secStrings then {
	Strs := rdStringsSec(R2);
      } else if SecId == secLabels then {
	Lbls := rdLabelsSec(R2);
      } else if SecId == secData then {
	(D, _) = rdDataVal(R2, Strs!, Lbls!);
	PkgData := D;
	HasData := .true;
      } else if SecId == secManSignatures then {
	(SCnt, P1) = rdULeb(R2);
	PCur = ref P1;
	Si = ref 0;
	while Si! < SCnt do {
	  (PIdx, Q1) = rdULeb(PCur!);
	  (VIdx, Q2) = rdULeb(Q1);
	  (Sig, Q3) = rdUtf8(Q2);
	  PkgNm = strAt(Strs!, PIdx);
	  VerStr = strAt(Strs!, VIdx);
	  Sigs := (Sigs!)[(PkgNm, VerStr) -> Sig];
	  PCur := Q3;
	  Si := Si! + 1;
	}
      };
      Cur := NextSec;
      SIx := SIx! + 1;
    };

    if ~HasData! then
      throw .exception("missing DATA section in STMN manifest");

    Entries = ref ({}:map[string,pEntry]);
    if .term("[]", RawPkgs) .= PkgData! then {
      for PkgItem in RawPkgs do {
	if .term(_, [.strg(PkgNm), .term("[]", RawVers)]) .= PkgItem then {
	  Vers = ref ([]:cons[(version,mInfo)]);
	  for VerItem in RawVers do {
	    if .term(_, [.strg(VerStr), .term("[]", RawPairs)]) .= VerItem then {
	      Ver = VerStr::version;
	      Info = ref ({}:map[string,string]);
	      for PairItem in RawPairs do {
		if .term(_, [.strg(K), .strg(V)]) .= PairItem then {
		  Info := (Info!)[K -> V];
		}
	      };
	      if Sig ?= (Sigs!)[(PkgNm, VerStr)] then {
		Info := (Info!)["signature" -> Sig];
	      };
	      Vers := [(Ver, .mInfo(Ver, Info!)),..Vers!];
	    } else {
	      throw .exception("malformed manifest version entry");
	    }
	  };
	  Entries := (Entries!)[PkgNm -> .pEntry(PkgNm, reverse(Vers!))];
	} else {
	  throw .exception("malformed manifest package entry");
	}
      }
    } else {
      throw .exception("manifest DATA section must be a list");
    };
    valis .man(Entries!)
  }
}
