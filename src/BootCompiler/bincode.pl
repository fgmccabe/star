:- module(bincode,[encodeBinPkg/5]).

:- use_module(library(assoc)).
:- use_module(library(protobufs)).
:- use_module(bindata).
:- use_module(ssa).
:- use_module(errors).

% STCO binary package format v1 using shared bindata container and VALUES encoding.

encodeBinPkg(pkg(PkgNm,PkgVer),OpSig,Imports,AssemDefs,Bytes) :-
  concreteVerString(PkgNm,PkgVer,VerStr),
  initState(St0),
  pkgInternStr(PkgNm,PkgNmIdx,St0,St1),
  pkgInternStr(VerStr,PkgVerIdx,St1,St2),
  collectImports(Imports,ImpPairs,St2,St3),
  collectTypeLabels(AssemDefs,St3,St4),
  encodeMethods(AssemDefs,0,MtdCount,MtdBody,[],St4,St5),
  buildSections(St5,OpSig,PkgNmIdx,PkgVerIdx,ImpPairs,MtdCount,MtdBody,SecCount,SecBytes),
  encHeader([0'S,0'T,0'C,0'O],0,SecCount,Bytes,SecBytes).

verString(defltVersion,"*") :- !.
verString(ver(Raw),S) :-
  ensureStr(Raw,S),
  S \= "", !.
verString(Ver,_) :-
  reportFatal("bincode: invalid import version %w",[Ver]).

concreteVerString(_PkgNm,ver(Raw),S) :-
  ensureStr(Raw,S),
  S \= "",
  S \= "*", !.
concreteVerString(PkgNm,Ver,_) :-
  reportFatal("bincode: package %s requires a concrete version, got %w",[PkgNm,Ver]).

initState(st(Bt, E,0,[], E,0,[], E,0,[])) :-
  initBinTables(Bt),
  empty_assoc(E).

pkgInternStr(RawStr,Idx,st(Bt0,EM,EC,ER,GM,GC,GR,CM,CC,CR),st(Bt1,EM,EC,ER,GM,GC,GR,CM,CC,CR)) :-
  internStr(RawStr,Idx,Bt0,Bt1).

pkgInternLbl(RawNm,Ar,CtorIx,st(Bt0,EM,EC,ER,GM,GC,GR,CM,CC,CR),st(Bt1,EM,EC,ER,GM,GC,GR,CM,CC,CR),Idx) :-
  internLbl(RawNm,Ar,CtorIx,Bt0,Bt1,Idx).

internEsc(RawNm,Idx,St0,St) :-
  ensureStr(RawNm,Nm),
  pkgInternStr(Nm,NmIdx,St0,st(Bt,EM,EC,ER,GM,GC,GR,CM,CC,CR)),
  (get_assoc(Nm,EM,Idx) ->
    EM1 = EM, EC1 = EC, ER1 = ER
  ; Idx = EC,
    EC1 is EC + 1,
    put_assoc(Nm,EM,Idx,EM1),
    ER1 = [NmIdx|ER]
  ),
  St = st(Bt,EM1,EC1,ER1,GM,GC,GR,CM,CC,CR).

internGlb(RawNm,Idx,St0,St) :-
  ensureStr(RawNm,Nm),
  pkgInternStr(Nm,NmIdx,St0,St1),
  pkgInternLbl(Nm,0,-1,St1,st(Bt,EM,EC,ER,GM,GC,GR,CM,CC,CR),InitLblIdx),
  (get_assoc(Nm,GM,Idx) ->
    GM1 = GM, GC1 = GC, GR1 = GR
  ; Idx = GC,
    GC1 is GC + 1,
    put_assoc(Nm,GM,Idx,GM1),
    GR1 = [NmIdx-InitLblIdx|GR]
  ),
  St = st(Bt,EM,EC,ER,GM1,GC1,GR1,CM,CC,CR).

putConst(Key,Entry,Idx,
         st(Bt,EM,EC,ER,GM,GC,GR,CM,CC,CR),
         st(Bt,EM,EC,ER,GM,GC,GR,CM1,CC1,CR1)) :-
  (get_assoc(Key,CM,Idx) ->
    CM1 = CM, CC1 = CC, CR1 = CR
  ; Idx = CC,
    CC1 is CC + 1,
    put_assoc(Key,CM,Idx,CM1),
    CR1 = [Entry|CR]
  ).

isTupleName(Nm) :-
  sub_string(Nm,0,2,_,"()").

internConst(voyd,Idx,St0,St) :- !,
  putConst(kVoid,cVoid,Idx,St0,St).
internConst(intgr(I),Idx,St0,St) :- !,
  putConst(kInt(I),cInt(I),Idx,St0,St).
internConst(flot(F),Idx,St0,St) :- !,
  FVal is float(F),
  protobufs:float64_codes(FVal,Bytes8),
  putConst(kFlt(Bytes8),cFlt(Bytes8),Idx,St0,St).
internConst(chr(Cp),Idx,St0,St) :- !,
  charCodePoint(Cp,Code),
  putConst(kChr(Code),cChr(Code),Idx,St0,St).
internConst(strg(S),Idx,St0,St) :- !,
  pkgInternStr(S,SIdx,St0,St1),
  putConst(kStr(SIdx),cStr(SIdx),Idx,St1,St).
internConst(lbl(Nm,Ar),Idx,St0,St) :- !,
  pkgInternLbl(Nm,Ar,-1,St0,St1,LIdx),
  putConst(kLbl(LIdx),cLbl(LIdx),Idx,St1,St).
internConst(bigx(S),Idx,St0,St) :- !,
  pkgInternStr(S,SIdx,St0,St1),
  putConst(kBig(SIdx),cBig(SIdx),Idx,St1,St).
internConst(enum(Nm),Idx,St0,St) :- !,
  pkgInternStr(Nm,SIdx,St0,St1),
  putConst(kEnum(SIdx),cEnum(SIdx),Idx,St1,St).
internConst(ctpl(lbl(Nm,Ar),Els),Idx,St0,St) :-
  isTupleName(Nm), !,
  (length(Els,Ar) -> true ; reportFatal("bincode: tuple arity mismatch for %s/%d",[Nm,Ar])),
  internConsts(Els,ArgIdxs,St0,St1),
  putConst(kTuple(ArgIdxs),cTuple(ArgIdxs),Idx,St1,St).
internConst(ctpl(lbl(Nm,Ar),Els),Idx,St0,St) :- !,
  (length(Els,Ar) -> true ; reportFatal("bincode: ctpl arity mismatch for %s/%d",[Nm,Ar])),
  internConsts(Els,ArgIdxs,St0,St1),
  pkgInternLbl(Nm,Ar,-1,St1,St2,LIdx),
  putConst(kTerm(LIdx,ArgIdxs),cTerm(LIdx,ArgIdxs),Idx,St2,St).
internConst(clos(Nm,Ar,Env,_Tp),Idx,St0,St) :- !,
  internConst(Env,EnvIdx,St0,St1),
  pkgInternLbl(Nm,Ar,-1,St1,St2,LIdx),
  putConst(kClos(LIdx,EnvIdx),cClos(LIdx,EnvIdx),Idx,St2,St).
internConst(lst(Els),Idx,St0,St) :- !,
  internConsts(Els,ElIdxs,St0,St1),
  putConst(kList(ElIdxs),cList(ElIdxs),Idx,St1,St).
internConst(Other,_,St,St) :-
  reportFatal("bincode: unsupported constant term %w",[Other]).

internConsts([],[],St,St).
internConsts([E|Es],[I|Is],St0,St) :-
  internConst(E,I,St0,St1),
  internConsts(Es,Is,St1,St).

charCodePoint(Cp,Cp) :- integer(Cp), !.
charCodePoint(Cp,Code) :- char_code(Cp,Code).

collectImports([],[],St,St).
collectImports([importPk(_,_,pkg(Nm,Ver))|Imps],[NmIdx-VerIdx|Pairs],St0,St) :-
  verString(Ver,VerStr),
  pkgInternStr(Nm,NmIdx,St0,St1),
  pkgInternStr(VerStr,VerIdx,St1,St2),
  collectImports(Imps,Pairs,St2,St).

collectTypeLabels([],St,St).
collectTypeLabels([ctpl(lbl("struct",3),[lbl(Nm,Ar),_,intgr(Ix)])|Defs],St0,St) :- !,
  pkgInternLbl(Nm,Ar,Ix,St0,St1,_),
  collectTypeLabels(Defs,St1,St).
collectTypeLabels([ctpl(lbl("type",3),[_,_,ctpl(_,Entries)])|Defs],St0,St) :- !,
  collectMapLabels(Entries,St0,St1),
  collectTypeLabels(Defs,St1,St).
collectTypeLabels([_|Defs],St0,St) :-
  collectTypeLabels(Defs,St0,St).

collectMapLabels([],St,St).
collectMapLabels([ctpl(_,[lbl(Nm,Ar),intgr(Ix)])|Es],St0,St) :- !,
  pkgInternLbl(Nm,Ar,Ix,St0,St1,_),
  collectMapLabels(Es,St1,St).
collectMapLabels([_|Es],St0,St) :-
  collectMapLabels(Es,St0,St).

encodeMethods([],Cnt,Cnt,O,O,St,St).
encodeMethods([ctpl(lbl("code",7),[lbl(Nm,Ar),PolTpl,_,intgr(LclCnt),ctpl(_,Lits),ctpl(_,CodeElems),_])|Defs],
              Cnt0,Cnt,O,Ox,St0,St) :- !,
  pkgInternLbl(Nm,Ar,-1,St0,St1,LblIdx),
  policyByte(PolTpl,PolByte),
  encULeb(LblIdx,O,O1),
  O1 = [PolByte|O2],
  encULeb(LclCnt,O2,O3),
  litArray(Lits,LitArr),
  encodeBlock(CodeElems,LitArr,O3,O4,St1,St2),
  Cnt1 is Cnt0 + 1,
  encodeMethods(Defs,Cnt1,Cnt,O4,Ox,St2,St).
encodeMethods([_|Defs],Cnt0,Cnt,O,Ox,St0,St) :-
  encodeMethods(Defs,Cnt0,Cnt,O,Ox,St0,St).

policyByte(ctpl(_,Pols),1) :- member(strg("soft"),Pols), !.
policyByte(_,0).

litArray(Lits,Arr) :-
  (Lits == [] -> Arr = lit_empty ; Arr =.. [lits|Lits]).

litAt(Arr,Idx,Lit) :-
  Idx1 is Idx + 1,
  arg(Idx1,Arr,Lit).

encodeBlock(Elems,LitArr,O,Ox,St0,St) :-
  encodeInsList(Elems,LitArr,0,InsCnt,Body,Ox,St0,St),
  encULeb(InsCnt,O,Body).

encodeInsList([],_,Cnt,Cnt,O,O,St,St) :- !.
encodeInsList([intgr(Op)|Rest],LitArr,Cnt0,Cnt,[Op|O1],Ox,St0,St) :- !,
  (ssa:opFormat(Op,FmtStr) -> true ; reportFatal("bincode: unknown opcode %d",[Op])),
  string_codes(FmtStr,FmtCodes),
  encodeOperands(FmtCodes,Rest,Rem,LitArr,O1,O2,St0,St1),
  Cnt1 is Cnt0 + 1,
  encodeInsList(Rem,LitArr,Cnt1,Cnt,O2,Ox,St1,St).
encodeInsList([Bad|_],_,_,_,_,_,_,_) :-
  reportFatal("bincode: unexpected code element %w",[Bad]).

encodeOperands([],Elems,Elems,_,O,O,St,St) :- !.
encodeOperands([C|Cs],[Elem|Rest],Rem,LitArr,O,Ox,St0,St) :- !,
  encodeOperand(C,Elem,LitArr,O,O1,St0,St1),
  encodeOperands(Cs,Rest,Rem,LitArr,O1,Ox,St1,St).
encodeOperands([C|_],[],_,_,_,_,_,_) :-
  reportFatal("bincode: truncated instruction operands for format %d",[C]).

encodeOperand(0's,intgr(LIdx),LitArr,O,Ox,St0,St) :- !,
  litAt(LitArr,LIdx,Lit),
  internConst(Lit,CIdx,St0,St),
  encULeb(CIdx,O,Ox).
encodeOperand(0'l,intgr(LIdx),LitArr,O,Ox,St0,St) :- !,
  litAt(LitArr,LIdx,Lit),
  internConst(Lit,CIdx,St0,St),
  encULeb(CIdx,O,Ox).
encodeOperand(C,intgr(V),_,O,Ox,St,St) :-
  (C =:= 0'v ; C =:= 0'o ; C =:= 0'p ; C =:= 0'm ; C =:= 0'a ; C =:= 0'i), !,
  encSLeb(V,O,Ox).
encodeOperand(C,ctpl(_,Vs),_,O,Ox,St,St) :-
  (C =:= 0'V ; C =:= 0'O ; C =:= 0'P), !,
  length(Vs,Len),
  encULeb(Len,O,O1),
  encodeSLebList(Vs,O1,Ox).
encodeOperand(0'g,strg(Nm),_,O,Ox,St0,St) :- !,
  internGlb(Nm,GIdx,St0,St),
  encULeb(GIdx,O,Ox).
encodeOperand(0'e,strg(Nm),_,O,Ox,St0,St) :- !,
  internEsc(Nm,EIdx,St0,St),
  encULeb(EIdx,O,Ox).
encodeOperand(0'b,intgr(Lvl),_,O,Ox,St,St) :- !,
  encULeb(Lvl,O,Ox).
encodeOperand(0'k,ctpl(_,SubElems),LitArr,O,Ox,St0,St) :- !,
  encodeBlock(SubElems,LitArr,O,Ox,St0,St).
encodeOperand(C,Elem,_,_,_,_,_) :-
  reportFatal("bincode: invalid operand code %d for %w",[C,Elem]).

encodeSLebList([],O,O) :- !.
encodeSLebList([intgr(V)|Vs],O,Ox) :- !,
  encSLeb(V,O,O1),
  encodeSLebList(Vs,O1,Ox).
encodeSLebList([Bad|_],_,_) :-
  reportFatal("bincode: expected integer in local list, got %w",[Bad]).

buildSections(st(Bt,_,EC,ER,_,GC,GR,_,CC,CR),
              OpSig,PkgNmIdx,PkgVerIdx,ImpPairs,MtdCount,MtdBody,SecCnt,Bytes) :-
  emitStringsSec(Bt,S1),
  emitLabelsSec(Bt,S2),
  encPkgInfoSec(OpSig,PkgNmIdx,PkgVerIdx,SPkg),
  encPairsSec(ImpPairs,SImp),
  reverse(ER,Escs),
  encIndexSec(EC,Escs,SEsc),
  reverse(GR,Glbs),
  encCountPairsSec(GC,Glbs,SGlb),
  reverse(CR,Consts),
  encValuesSec(CC,Consts,SVal),
  secStrings(IdStr),
  secLabels(IdLbl),
  secPkgInfo(IdPkg),
  secImports(IdImp),
  secEscapes(IdEsc),
  secGlobals(IdGlb),
  secValues(IdVal),
  secCode(IdCode),
  wrapSection(IdStr,S1,Bytes,B1),
  wrapSection(IdLbl,S2,B1,B2),
  wrapSection(IdPkg,SPkg,B2,B3),
  wrapSection(IdImp,SImp,B3,B4),
  wrapSection(IdEsc,SEsc,B4,B5),
  wrapSection(IdGlb,SGlb,B5,B6),
  wrapSection(IdVal,SVal,B6,B7),
  (MtdCount > 0 ->
    encULeb(MtdCount,SCode,MtdBody),
    wrapSection(IdCode,SCode,B7,[]),
    SecCnt = 8
  ; B7 = [],
    SecCnt = 7
  ).

encPkgInfoSec(OpSig,PkgNmIdx,PkgVerIdx,Bytes) :-
  encU64(OpSig,Bytes,O1),
  encULeb(PkgNmIdx,O1,O2),
  encULeb(PkgVerIdx,O2,[]).

encPairsSec(Pairs,Bytes) :-
  length(Pairs,Cnt),
  encCountPairsSec(Cnt,Pairs,Bytes).

encCountPairsSec(Cnt,Pairs,Bytes) :-
  encULeb(Cnt,Bytes,O1),
  encPairList(Pairs,O1,[]).

encIndexSec(Count,Idxs,Bytes) :-
  encULeb(Count,Bytes,O1),
  encULebList(Idxs,O1,[]).

encValuesSec(Count,Consts,Bytes) :-
  encULeb(Count,Bytes,O1),
  encValueList(Consts,O1,[]).

encValueList([],O,O).
encValueList([C|Cs],O,Ox) :-
  encValue(C,O,O1),
  encValueList(Cs,O1,Ox).

encRefList([],O,O).
encRefList([Idx|Is],O,Ox) :-
  dtRef(Tag),
  O = [Tag|O1],
  encULeb(Idx,O1,O2),
  encRefList(Is,O2,Ox).

encValue(cVoid,[Tag|O],O) :- dtVoid(Tag).
encValue(cInt(I),[Tag|O],Ox) :- dtInt(Tag), encSLeb(I,O,Ox).
encValue(cFlt(B8),[Tag|O],Ox) :- dtFlt(Tag), append(B8,Ox,O).
encValue(cChr(Cp),[Tag|O],Ox) :- dtChr(Tag), encULeb(Cp,O,Ox).
encValue(cStr(SIdx),[Tag|O],Ox) :- dtStr(Tag), encULeb(SIdx,O,Ox).
encValue(cBig(SIdx),[Tag|O],Ox) :- dtBig(Tag), encULeb(SIdx,O,Ox).
encValue(cLbl(LIdx),[Tag|O],Ox) :- dtLbl(Tag), encULeb(LIdx,O,Ox).
encValue(cEnum(SIdx),[Tag|O],Ox) :- dtEnum(Tag), encULeb(SIdx,O,Ox).
encValue(cTuple(Args),[Tag|O],Ox) :-
  dtTuple(Tag),
  length(Args,Ar),
  encULeb(Ar,O,O1),
  encRefList(Args,O1,Ox).
encValue(cTerm(LIdx,Args),[Tag|O],Ox) :-
  dtTerm(Tag),
  encULeb(LIdx,O,O1),
  encRefList(Args,O1,Ox).
encValue(cClos(LIdx,EnvIdx),[Tag|O],Ox) :-
  dtClos(Tag),
  encULeb(LIdx,O,O1),
  dtRef(RefTag),
  O1 = [RefTag|O2],
  encULeb(EnvIdx,O2,Ox).
encValue(cList(Els),[Tag|O],Ox) :-
  dtList(Tag),
  length(Els,Len),
  encULeb(Len,O,O1),
  encRefList(Els,O1,Ox).
