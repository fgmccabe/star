:- module(manifest,[readManifest/2,
		    dispManifest/1,showManifest/3,
		    writeManifest/2]).

:- use_module(library(assoc)).
:- use_module(uri).
:- use_module(misc).
:- use_module(resource).
:- use_module(bindata).
:- use_module(errors).

% STMN binary manifest format v1 using shared bindata container and DATA encoding.

readManifest(Path,Manifest) :-
  readBytes(Path,Bytes),
  decodeBinManifest(Bytes,Manifest).

writeManifest(Fn,M) :-
  encodeBinManifest(M,Bytes),
  writeBytes(Fn,Bytes).

encodeBinManifest(man(Entries),Bytes) :-
  initBinTables(Bt0),
  buildManData(Entries,PkgData,0,SigCnt,SigBody,[],Bt0,Bt1),
  encDataVal(PkgData,DataBytes,[],Bt1,Bt2),
  emitStringsSec(Bt2,StrBytes),
  secStrings(SecStr),
  secData(SecData),
  secManSignatures(SecSig),
  wrapSection(SecStr,StrBytes,SecBytes,B1),
  (SigCnt > 0 ->
    encULeb(SigCnt,S3,SigBody),
    wrapSection(SecData,DataBytes,B1,B2),
    wrapSection(SecSig,S3,B2,[]),
    SecCount = 3
  ; wrapSection(SecData,DataBytes,B1,[]),
    SecCount = 2
  ),
  encHeader([0'S,0'T,0'M,0'N],0,SecCount,Bytes,SecBytes).

buildManData([],lst([]),SC,SC,SO,SO,Bt,Bt) :- !.
buildManData(Entries,lst(PkgTerms),SC0,SC,SO,SOx,Bt0,Bt) :-
  buildManEntries(Entries,PkgTerms,SC0,SC,SO,SOx,Bt0,Bt).

buildManEntries([],[],SC,SC,SO,SO,Bt,Bt).
buildManEntries([entry(Pkg,Vers)|Es],[tpl([strg(Pkg),lst(VerTerms)])|Rest],SC0,SC,SO,SOx,Bt0,Bt) :-
  internStr(Pkg,PkgIdx,Bt0,Bt1),
  buildManVersions(Vers,PkgIdx,VerTerms,SC0,SC1,SO,SO1,Bt1,Bt2),
  buildManEntries(Es,Rest,SC1,SC,SO1,SOx,Bt2,Bt).

buildManVersions([],_,[],SC,SC,SO,SO,Bt,Bt).
buildManVersions([(Ver,Sig,SrcUri,fl(Code))|Vs],PkgIdx,
                 [tpl([strg(VerStr),lst([tpl([strg("source"),strg(SrcStr)]),
                                         tpl([strg("code"),strg(Code)])])])|Rest],
                 SC0,SC,SO,SOx,Bt0,Bt) :-
  manVerStr(Ver,VerStr),
  showUri(SrcUri,UChrs,[]),
  string_chars(SrcStr,UChrs),
  internStr(VerStr,VerIdx,Bt0,Bt1),
  encULeb(PkgIdx,SO,SO1),
  encULeb(VerIdx,SO1,SO2),
  encUtf8(Sig,SO2,SO3),
  SC1 is SC0 + 1,
  buildManVersions(Vs,PkgIdx,Rest,SC1,SC,SO3,SOx,Bt1,Bt).

manVerStr(defltVersion,"*") :- !.
manVerStr(ver(V),V).

decodeBinManifest(Bytes,man(Entries)) :-
  decHeader(Bytes,[0'S,0'T,0'M,0'N],_Flags,SecCnt,Rest),
  decSections(SecCnt,Rest,Secs),
  secStrings(SecStr),
  secLabels(SecLbl),
  secData(SecData),
  secManSignatures(SecSig),
  member(SecStr-StrPayload,Secs),
  decStringsSec(StrPayload,Strs),
  (member(SecLbl-LblPayload,Secs) -> decLabelsSec(LblPayload,Lbls) ; empty_assoc(Lbls)),
  member(SecData-DataPayload,Secs),
  decDataVal(DataPayload,Strs,Lbls,lst(RawPkgs),[]),
  (member(SecSig-SigPayload,Secs) -> decManSigs(SigPayload,Strs,Sigs) ; empty_assoc(Sigs)),
  buildDecodedEntries(RawPkgs,Sigs,Entries).

decManSigs(Payload,Strs,SigMap) :-
  decULeb(Cnt,Payload,R0),
  empty_assoc(E),
  decManSigLoop(Cnt,R0,Strs,E,SigMap).

decManSigLoop(0,_,_,Map,Map) :- !.
decManSigLoop(N,R0,Strs,Map0,Map) :-
  decULeb(PIdx,R0,R1),
  decULeb(VIdx,R1,R2),
  decUtf8(Sig,R2,R3),
  get_assoc(PIdx,Strs,PkgNm),
  get_assoc(VIdx,Strs,VerNm),
  put_assoc(PkgNm-VerNm,Map0,Sig,Map1),
  N1 is N - 1,
  decManSigLoop(N1,R3,Strs,Map1,Map).

buildDecodedEntries([],_,[]).
buildDecodedEntries([tpl([strg(Pkg),lst(Vers)])|Ps],Sigs,[entry(Pkg,VList)|Es]) :-
  buildDecodedVersions(Vers,Pkg,Sigs,VList),
  buildDecodedEntries(Ps,Sigs,Es).

buildDecodedVersions([],_,_,[]).
buildDecodedVersions([tpl([strg(VerStr),lst(Pairs)])|Vs],Pkg,Sigs,[(Ver,Sig,SrcUri,fl(Code))|Rest]) :-
  (VerStr == "*" -> Ver = defltVersion ; Ver = ver(VerStr)),
  findDecodedPair("source",Pairs,Src),
  findDecodedPair("code",Pairs,Code),
  (get_assoc(Pkg-VerStr,Sigs,Sig) -> true ; Sig = ""),
  parseURI(Src,SrcUri),
  buildDecodedVersions(Vs,Pkg,Sigs,Rest).

findDecodedPair(Key,[tpl([strg(K),strg(V)])|Rs],Val) :-
  (K == Key -> Val = V ; findDecodedPair(Key,Rs,Val)).
findDecodedPair(Key,[_|Rs],Val) :-
  findDecodedPair(Key,Rs,Val).

dispManifest(M) :-
  showManifest(M,Chrs,[]),
  string_chars(Txt,Chrs),
  writeln(Txt).

showManifest(man(E),O,Ox) :-
  appStr("manifest",O,O1),
  appStr("{\n",O1,O2),
  showEntries(E,O2,O3),
  appStr("}\n",O3,Ox).

showEntries([],O,O).
showEntries([E|M],O,Ox) :-
  showEntry(E,O,O1),
  showEntries(M,O1,Ox).

showEntry(entry(Pkg,Versions),O,Ox) :-
  appStr("  ",O,O0),
  appStr(Pkg,O0,O1),
  appStr(":{\n",O1,O2),
  showVersions(Versions,O2,O3),
  appStr("  }\n",O3,Ox).

showVersions([],O,O).
showVersions([V|M],O,Ox) :-
  showVersion(V,O,O1),
  showVersions(M,O1,Ox).

showVersion((V,Sig,U,F),O,Ox) :-
  appStr("    ",O,O1),
  showV(V,O1,O2),
  appStr(":",O2,O3),
  appQuoted(Sig,'"',O3,O4),
  appStr("@",O4,O5),
  showFileName(F,O5,O6),
  appStr("[",O6,O7),
  showUri(U,O7,O8),
  appStr("]\n",O8,Ox).

showV(ver(V),O,Ox) :-
  appStr(V,O,Ox).
showV(defltVersion,O,Ox) :-
  appStr("*",O,Ox).

showFileName(fl(Nm),O,Ox) :-
  appStr(Nm,O,Ox).
