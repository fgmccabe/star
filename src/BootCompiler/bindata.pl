:- module(bindata,[
    binFormatVersion/1,
    secStrings/1, secLabels/1, secData/1, secValues/1, secPkgInfo/1,
    secManSignatures/1,
    secImports/1, secEscapes/1, secGlobals/1, secCode/1, secDebug/1,
    dtVoid/1, dtInt/1, dtFlt/1, dtChr/1, dtStr/1, dtBig/1,
    dtLbl/1, dtEnum/1, dtTuple/1, dtTerm/1, dtList/1, dtClos/1, dtRef/1,
    ensureStr/2,
    initBinTables/1,
    internStr/4,
    internLbl/6,
    emitStringsSec/2,
    emitLabelsSec/2,
    encHeader/5,
    wrapSection/4,
    encUtf8/3,
    encU64/3,
    encULeb/3,
    encSLeb/3,
    encULebList/3,
    encPairList/3,
    encDataVal/4,
    encDataVal/5,
    encodeMessage/2,
    decHeader/4,
    decHeader/5,
    decSections/3,
    decStringsSec/2,
    decLabelsSec/2,
    decDataVal/5,
    decUtf8/3,
    decU16/3,
    decU64/3,
    decULeb/3,
    decSLeb/3,
    takeBytes/4,
    decodeMessage/2
  ]).

:- use_module(library(assoc)).
:- use_module(library(protobufs)).
:- use_module(errors).

% Shared container & data codec for STMS/STMN/STCO v1.

binFormatVersion(1).

secStrings(1).
secLabels(2).
secData(3).
secValues(4).
secPkgInfo(15).
secManSignatures(16).
secImports(16).
secEscapes(17).
secGlobals(18).
secCode(19).
secDebug(20).

dtVoid(0).
dtInt(1).
dtFlt(2).
dtChr(3).
dtStr(4).
dtBig(5).
dtLbl(6).
dtEnum(7).
dtTuple(8).
dtTerm(9).
dtList(10).
dtClos(11).
dtRef(12).

ensureStr(Raw,Str) :-
  (string(Raw) -> Str = Raw ; atom_string(Raw,Str)).

initBinTables(bt(E,0,[], E,0,E)) :-
  empty_assoc(E).

internStr(RawStr,Idx,
          bt(SM,SC,SR, LM,LC,LB),
          bt(SM1,SC1,SR1, LM,LC,LB)) :-
  ensureStr(RawStr,Str),
  (get_assoc(Str,SM,Idx) ->
    SM1 = SM, SC1 = SC, SR1 = SR
  ; Idx = SC,
    SC1 is SC + 1,
    put_assoc(Str,SM,Idx,SM1),
    SR1 = [Str|SR]
  ).

% Merges ctorIndex >= 0 over -1 when the same name/arity is seen again.
internLbl(RawNm,Ar,CtorIx,Bt0,Bt,Idx) :-
  ensureStr(RawNm,Nm),
  internStr(Nm,NmIdx,Bt0,bt(SM,SC,SR, LM,LC,LB)),
  Key = Nm-Ar,
  (get_assoc(Key,LM,Idx-OldIx) ->
    (CtorIx >= 0, OldIx < 0 ->
      put_assoc(Key,LM,Idx-CtorIx,LM1),
      put_assoc(Idx,LB,lbl(NmIdx,Ar,CtorIx),LB1)
    ; LM1 = LM, LB1 = LB
    ),
    LC1 = LC
  ; Idx = LC,
    LC1 is LC + 1,
    put_assoc(Key,LM,Idx-CtorIx,LM1),
    put_assoc(Idx,LB,lbl(NmIdx,Ar,CtorIx),LB1)
  ),
  Bt = bt(SM,SC,SR, LM1,LC1,LB1).

emitStringsSec(bt(_,SC,SR, _,_,_),Bytes) :-
  reverse(SR,Strs),
  encULeb(SC,Bytes,O1),
  encStrList(Strs,O1,[]).

encStrList([],O,O).
encStrList([S|Ss],O,Ox) :-
  encUtf8(S,O,O1),
  encStrList(Ss,O1,Ox).

emitLabelsSec(bt(_,_,_, _,LC,LB),Bytes) :-
  encULeb(LC,Bytes,O1),
  encLblEntries(0,LC,LB,O1,[]).

encLblEntries(I,N,_,O,O) :- I >= N, !.
encLblEntries(I,N,LB,O,Ox) :-
  get_assoc(I,LB,lbl(NmIdx,Ar,CtorIx)),
  encULeb(NmIdx,O,O1),
  encULeb(Ar,O1,O2),
  encSLeb(CtorIx,O2,O3),
  I1 is I + 1,
  encLblEntries(I1,N,LB,O3,Ox).

encHeader([M0,M1,M2,M3],Flags,SecCount,[M0,M1,M2,M3,1,0,F0,F1|O1],Ox) :-
  F0 is Flags /\ 0xff,
  F1 is (Flags >> 8) /\ 0xff,
  encULeb(SecCount,O1,Ox).

wrapSection(SecId,Payload,[SecId|O1],Ox) :-
  length(Payload,Len),
  encULeb(Len,O1,O2),
  append(Payload,Ox,O2).

encUtf8(Str,O,Ox) :-
  ensureStr(Str,S),
  string_bytes(S,Utf8,utf8),
  length(Utf8,Len),
  encULeb(Len,O,O1),
  append(Utf8,Ox,O1).

encU64(V,[B0,B1,B2,B3,B4,B5,B6,B7|Ox],Ox) :-
  B0 is V /\ 0xff,
  B1 is (V >> 8) /\ 0xff,
  B2 is (V >> 16) /\ 0xff,
  B3 is (V >> 24) /\ 0xff,
  B4 is (V >> 32) /\ 0xff,
  B5 is (V >> 40) /\ 0xff,
  B6 is (V >> 48) /\ 0xff,
  B7 is (V >> 56) /\ 0xff.

encULeb(N,[N|Ox],Ox) :- N >= 0, N < 128, !.
encULeb(N,[B|O],Ox) :-
  N >= 128, !,
  B is (N /\ 0x7f) \/ 0x80,
  N1 is N >> 7,
  encULeb(N1,O,Ox).
encULeb(N,_,_) :-
  reportFatal("bindata: negative unsigned LEB128 value %d",[N]).

encSLeb(N,[B0|Ox],Ox) :-
  B0 is N /\ 0x7f,
  N1 is N >> 7,
  ((N1 =:= 0, B0 /\ 0x40 =:= 0) ; (N1 =:= -1, B0 /\ 0x40 =\= 0)), !.
encSLeb(N,[B|O],Ox) :-
  B is (N /\ 0x7f) \/ 0x80,
  N1 is N >> 7,
  encSLeb(N1,O,Ox).

encULebList([],O,O).
encULebList([I|Is],O,Ox) :-
  encULeb(I,O,O1),
  encULebList(Is,O1,Ox).

encPairList([],O,O).
encPairList([A-B|Ps],O,Ox) :-
  encULeb(A,O,O1),
  encULeb(B,O1,O2),
  encPairList(Ps,O2,Ox).

% Recursive data encoder (single-mode tags referencing STRINGS/LABELS).
encDataVal(voyd,[0|Ox],Ox,Bt,Bt) :- !.
encDataVal(intgr(I),[1|O],Ox,Bt,Bt) :- !,
  encSLeb(I,O,Ox).
encDataVal(flot(F),[2|O],Ox,Bt,Bt) :- !,
  FVal is float(F),
  protobufs:float64_codes(FVal,B8),
  append(B8,Ox,O).
encDataVal(chr(Cp),[3|O],Ox,Bt,Bt) :- !,
  (integer(Cp) -> Code = Cp ; char_code(Cp,Code)),
  encULeb(Code,O,Ox).
encDataVal(strg(S),[4|O],Ox,Bt0,Bt) :- !,
  internStr(S,SIdx,Bt0,Bt),
  encULeb(SIdx,O,Ox).
encDataVal(bigx(S),[5|O],Ox,Bt0,Bt) :- !,
  internStr(S,SIdx,Bt0,Bt),
  encULeb(SIdx,O,Ox).
encDataVal(lbl(Nm,Ar),[6|O],Ox,Bt0,Bt) :- !,
  internLbl(Nm,Ar,-1,Bt0,Bt,LIdx),
  encULeb(LIdx,O,Ox).
encDataVal(enum(Nm),[7|O],Ox,Bt0,Bt) :- !,
  internStr(Nm,SIdx,Bt0,Bt),
  encULeb(SIdx,O,Ox).
encDataVal(tpl(Els),[8|O],Ox,Bt0,Bt) :- !,
  length(Els,Ar),
  encULeb(Ar,O,O1),
  encDataList(Els,O1,Ox,Bt0,Bt).
encDataVal(ctpl(lbl(Nm,Ar),Els),[9|O],Ox,Bt0,Bt) :- !,
  (length(Els,Ar) -> true ; reportFatal("bindata: ctpl arity mismatch for %s/%d",[Nm,Ar])),
  internLbl(Nm,Ar,-1,Bt0,Bt1,LIdx),
  encULeb(LIdx,O,O1),
  encDataList(Els,O1,Ox,Bt1,Bt).
encDataVal(lst(Els),[10|O],Ox,Bt0,Bt) :- !,
  length(Els,Cnt),
  encULeb(Cnt,O,O1),
  encDataList(Els,O1,Ox,Bt0,Bt).
encDataVal(clos(Nm,Ar,Env,_Tp),[11|O],Ox,Bt0,Bt) :- !,
  internLbl(Nm,Ar,-1,Bt0,Bt1,LIdx),
  encULeb(LIdx,O,O1),
  encDataVal(Env,O1,Ox,Bt1,Bt).
encDataVal(Other,_,_,_,_) :-
  reportFatal("bindata: unsupported data term %w",[Other]).

encDataList([],O,O,Bt,Bt).
encDataList([E|Es],O,Ox,Bt0,Bt) :-
  encDataVal(E,O,O1,Bt0,Bt1),
  encDataList(Es,O1,Ox,Bt1,Bt).

encDataVal(Val,O,Ox,Bt) :-
  encDataVal(Val,O,Ox,Bt,_).

encodeMessage(Val,Bytes) :-
  initBinTables(Bt0),
  encDataVal(Val,DataBytes,[],Bt0,Bt1),
  emitStringsSec(Bt1,StrBytes),
  Bt1 = bt(_,_,_, _,LblCnt,_),
  wrapSection(1,StrBytes,SecBytes,B1),
  (LblCnt > 0 ->
    emitLabelsSec(Bt1,LblBytes),
    wrapSection(2,LblBytes,B1,B2),
    wrapSection(3,DataBytes,B2,[]),
    SecCnt = 3
  ; wrapSection(3,DataBytes,B1,[]),
    SecCnt = 2
  ),
  encHeader([0'S,0'T,0'M,0'S],0,SecCnt,Bytes,SecBytes).

% Decoders
decHeader([M0,M1,M2,M3|R0],[M0,M1,M2,M3],Flags,SecCnt,R) :-
  decU16(Ver,R0,R1),
  Ver =:= 1,
  decU16(Flags,R1,R2),
  decULeb(SecCnt,R2,R).

decHeader(Bytes,Magic,Flags,SecCnt) :-
  decHeader(Bytes,Magic,Flags,SecCnt,_).

decSections(0,[],[]) :- !.
decSections(N,[SecId|R0],[SecId-Payload|Rest]) :-
  N > 0,
  decULeb(SecLen,R0,R1),
  takeBytes(SecLen,R1,Payload,R2),
  N1 is N - 1,
  decSections(N1,R2,Rest).

decStringsSec(Payload,StrMap) :-
  decULeb(Cnt,Payload,R0),
  empty_assoc(E),
  decStrLoop(0,Cnt,R0,E,StrMap).

decStrLoop(I,N,[],Map,Map) :- I >= N, !.
decStrLoop(I,N,R0,Map0,Map) :-
  I < N,
  decUtf8(S,R0,R1),
  put_assoc(I,Map0,S,Map1),
  I1 is I + 1,
  decStrLoop(I1,N,R1,Map1,Map).

decLabelsSec(Payload,LblMap) :-
  decULeb(Cnt,Payload,R0),
  empty_assoc(E),
  decLblLoop(0,Cnt,R0,E,LblMap).

decLblLoop(I,N,[],Map,Map) :- I >= N, !.
decLblLoop(I,N,R0,Map0,Map) :-
  I < N,
  decULeb(NmIdx,R0,R1),
  decULeb(Ar,R1,R2),
  decSLeb(CtorIx,R2,R3),
  put_assoc(I,Map0,lbl(NmIdx,Ar,CtorIx),Map1),
  I1 is I + 1,
  decLblLoop(I1,N,R3,Map1,Map).

decDataVal([0|R],_,_,voyd,R) :- !.
decDataVal([1|R0],_,_,intgr(I),R) :- !,
  decSLeb(I,R0,R).
decDataVal([2|R0],_,_,flot(F),R) :- !,
  takeBytes(8,R0,B8,R),
  protobufs:float64_codes(F,B8).
decDataVal([3|R0],_,_,chr(Cp),R) :- !,
  decULeb(Cp,R0,R).
decDataVal([4|R0],Strs,_,strg(S),R) :- !,
  decULeb(SIdx,R0,R),
  get_assoc(SIdx,Strs,S).
decDataVal([5|R0],Strs,_,bigx(S),R) :- !,
  decULeb(SIdx,R0,R),
  get_assoc(SIdx,Strs,S).
decDataVal([6|R0],Strs,Lbls,lbl(Nm,Ar),R) :- !,
  decULeb(LIdx,R0,R),
  get_assoc(LIdx,Lbls,lbl(NmIdx,Ar,_)),
  get_assoc(NmIdx,Strs,Nm).
decDataVal([7|R0],Strs,_,enum(Nm),R) :- !,
  decULeb(SIdx,R0,R),
  get_assoc(SIdx,Strs,Nm).
decDataVal([8|R0],Strs,Lbls,tpl(Els),R) :- !,
  decULeb(Ar,R0,R1),
  decDataList(Ar,R1,Strs,Lbls,Els,R).
decDataVal([9|R0],Strs,Lbls,ctpl(lbl(Nm,Ar),Els),R) :- !,
  decULeb(LIdx,R0,R1),
  get_assoc(LIdx,Lbls,lbl(NmIdx,Ar,_)),
  get_assoc(NmIdx,Strs,Nm),
  decDataList(Ar,R1,Strs,Lbls,Els,R).
decDataVal([10|R0],Strs,Lbls,lst(Els),R) :- !,
  decULeb(Cnt,R0,R1),
  decDataList(Cnt,R1,Strs,Lbls,Els,R).
decDataVal([11|R0],Strs,Lbls,clos(Nm,Ar,Env,none),R) :- !,
  decULeb(LIdx,R0,R1),
  get_assoc(LIdx,Lbls,lbl(NmIdx,Ar,_)),
  get_assoc(NmIdx,Strs,Nm),
  decDataVal(R1,Strs,Lbls,Env,R).

decDataList(0,R,_,_,[],R) :- !.
decDataList(N,R0,Strs,Lbls,[E|Es],R) :-
  N > 0,
  decDataVal(R0,Strs,Lbls,E,R1),
  N1 is N - 1,
  decDataList(N1,R1,Strs,Lbls,Es,R).

decodeMessage(Bytes,Val) :-
  decHeader(Bytes,[0'S,0'T,0'M,0'S],_Flags,SecCnt,Rest),
  decSections(SecCnt,Rest,Secs),
  member(1-StrPayload,Secs),
  decStringsSec(StrPayload,Strs),
  (member(2-LblPayload,Secs) -> decLabelsSec(LblPayload,Lbls) ; empty_assoc(Lbls)),
  member(3-DataPayload,Secs),
  decDataVal(DataPayload,Strs,Lbls,Val,[]).

decUtf8(Str,R0,Rx) :-
  decULeb(Len,R0,R1),
  takeBytes(Len,R1,Bytes,Rx),
  string_bytes(Str,Bytes,utf8).

decU16(V,[B0,B1|R],R) :-
  V is B0 \/ (B1 << 8).

decU64(V,[B0,B1,B2,B3,B4,B5,B6,B7|R],R) :-
  V is B0 \/ (B1 << 8) \/ (B2 << 16) \/ (B3 << 24)
    \/ (B4 << 32) \/ (B5 << 40) \/ (B6 << 48) \/ (B7 << 56).

decULeb(N,R0,Rx) :- decULeb_(R0,0,0,N,Rx).

decULeb_([B|R],Acc,Shift,N,Rx) :-
  Acc1 is Acc \/ ((B /\ 0x7f) << Shift),
  (B /\ 0x80 =:= 0 ->
    N = Acc1, Rx = R
  ; Shift1 is Shift + 7,
    decULeb_(R,Acc1,Shift1,N,Rx)
  ).

decSLeb(N,R0,Rx) :- decSLeb_(R0,0,0,N,Rx).

decSLeb_([B|R],Acc,Shift,N,Rx) :-
  Acc1 is Acc \/ ((B /\ 0x7f) << Shift),
  Shift1 is Shift + 7,
  (B /\ 0x80 =:= 0 ->
    ((B /\ 0x40) =\= 0 ->
      N is Acc1 \/ (-1 << Shift1)
    ; N = Acc1
    ),
    Rx = R
  ; decSLeb_(R,Acc1,Shift1,N,Rx)
  ).

takeBytes(0,R,[],R) :- !.
takeBytes(N,[B|R],[B|Bs],Rx) :-
  N > 0,
  N1 is N - 1,
  takeBytes(N1,R,Bs,Rx).
