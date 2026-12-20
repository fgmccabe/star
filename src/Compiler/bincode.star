star.compiler.bincode{
  import star.
  import star.pkg.
  import star.compiler.bindata.
  import star.compiler.data.
  import star.compiler.errors.
  import star.compiler.ssa.

  -- STCO binary package format v1 using shared bindata container and VALUES encoding.

  constKey ::=
    .kInt(integer)
    | .kFlt(integer)
    | .kChr(integer)
    | .kStr(integer)
    | .kLbl(integer)
    | .kBig(integer)
    | .kTuple(cons[integer])
    | .kTerm(integer, cons[integer])
    | .kClos(integer, integer)
    | .kList(cons[integer]).

  eqIntList:(cons[integer], cons[integer]) => boolean.
  eqIntList([], []) => .true.
  eqIntList([A,..As], [B,..Bs]) => A == B && eqIntList(As, Bs).
  eqIntList(_, _) default => .false.

  hashIntList:(cons[integer], integer) => integer.
  hashIntList([], H) => H.
  hashIntList([A,..As], H) => hashIntList(As, H * 37 + A).

  implementation equality[constKey] => {
    .kInt(A) == .kInt(B) => A == B.
    .kFlt(A) == .kFlt(B) => A == B.
    .kChr(A) == .kChr(B) => A == B.
    .kStr(A) == .kStr(B) => A == B.
    .kLbl(A) == .kLbl(B) => A == B.
    .kBig(A) == .kBig(B) => A == B.
    .kTuple(A1) == .kTuple(A2) => eqIntList(A1, A2).
    .kTerm(L1, A1) == .kTerm(L2, A2) => L1 == L2 && eqIntList(A1, A2).
    .kClos(L1, E1) == .kClos(L2, E2) => L1 == L2 && E1 == E2.
    .kList(A1) == .kList(A2) => eqIntList(A1, A2).
    _ == _ default => .false.
  }

  implementation hashable[constKey] => {
    hash(.kInt(A)) => A * 37 + 1.
    hash(.kFlt(A)) => A * 37 + 2.
    hash(.kChr(A)) => A * 37 + 3.
    hash(.kStr(A)) => A * 37 + 4.
    hash(.kLbl(A)) => A * 37 + 5.
    hash(.kBig(A)) => A * 37 + 6.
    hash(.kTuple(As)) => hashIntList(As, 8).
    hash(.kTerm(L, As)) => hashIntList(As, L * 37 + 9).
    hash(.kClos(L, E)) => (L * 37 + E) * 37 + 11.
    hash(.kList(As)) => hashIntList(As, 10).
  }

  binState ::= binState{
    bt: binTables.
    escMap: ref map[string, integer].
    escCnt: ref integer.
    escRev: ref cons[integer].
    glbMap: ref map[string, integer].
    glbCnt: ref integer.
    glbRev: ref cons[(integer, integer)].
    cstMap: ref map[constKey, integer].
    cstCnt: ref integer.
    cstRev: ref cons[constKey].
  }.

  newState:() => binState.
  newState() => binState{
    bt = newBinTables().
    escMap = ref ({}:map[string, integer]).
    escCnt = ref 0.
    escRev = ref ([]:cons[integer]).
    glbMap = ref ({}:map[string, integer]).
    glbCnt = ref 0.
    glbRev = ref ([]:cons[(integer, integer)]).
    cstMap = ref ({}:map[constKey, integer]).
    cstCnt = ref 0.
    cstRev = ref ([]:cons[constKey]).
  }.

  internEsc:(binState, string) => integer.
  internEsc(St, Nm) => valof{
    if Ix ?= (St.escMap!)[Nm] then {
      valis Ix
    } else {
      NmIdx = internStr(St.bt, Nm);
      Ix = St.escCnt!;
      St.escCnt := Ix + 1;
      St.escMap := (St.escMap!)[Nm -> Ix];
      St.escRev := [NmIdx,..St.escRev!];
      valis Ix
    }
  }

  internGlb:(binState, string) => integer.
  internGlb(St, Nm) => valof{
    if Ix ?= (St.glbMap!)[Nm] then {
      valis Ix
    } else {
      NmIdx = internStr(St.bt, Nm);
      InitLblIdx = internLbl(St.bt, .tLbl(Nm, 0), -1);
      Ix = St.glbCnt!;
      St.glbCnt := Ix + 1;
      St.glbMap := (St.glbMap!)[Nm -> Ix];
      St.glbRev := [(NmIdx, InitLblIdx),..St.glbRev!];
      valis Ix
    }
  }

  putConst:(binState, constKey) => integer.
  putConst(St, Key) => valof{
    if Ix ?= (St.cstMap!)[Key] then {
      valis Ix
    } else {
      Ix = St.cstCnt!;
      St.cstCnt := Ix + 1;
      St.cstMap := (St.cstMap!)[Key -> Ix];
      St.cstRev := [Key,..St.cstRev!];
      valis Ix
    }
  }

  isTupleOp:(string) => boolean.
  isTupleOp(Op) => _str_start("()", Op).

  internConst:(binState, data) => integer.
  internConst(St, D) => case D in {
    | .intgr(I) => putConst(St, .kInt(I))
    | .flot(F) => putConst(St, .kFlt(_float_bits(F)))
    | .chr(C) => putConst(St, .kChr(C::integer))
    | .strg(S) => putConst(St, .kStr(internStr(St.bt, S)))
    | .symb(Lbl) => putConst(St, .kLbl(internLbl(St.bt, Lbl, -1)))
    | .bigi(B) => putConst(St, .kBig(internStr(St.bt, B::string)))
    | .term("[]", Els) => valof{
        ElIdxs = internConsts(St, Els);
        valis putConst(St, .kList(ElIdxs))
      }
    | .term(Op, Args) where isTupleOp(Op) => valof{
        ArgIdxs = internConsts(St, Args);
        valis putConst(St, .kTuple(ArgIdxs))
      }
    | .term(Op, Args) => valof{
        ArgIdxs = internConsts(St, Args);
        LIdx = internLbl(St.bt, .tLbl(Op, size(Args)), -1);
        valis putConst(St, .kTerm(LIdx, ArgIdxs))
      }
    | .clos(Lbl, Env, _) => valof{
        EnvIdx = internConst(St, Env);
        LIdx = internLbl(St.bt, Lbl, -1);
        valis putConst(St, .kClos(LIdx, EnvIdx))
      }
  }

  internConsts:(binState, cons[data]) => cons[integer].
  internConsts(St, Es) => valof{
    Rev = ref ([]:cons[integer]);
    for E in Es do {
      Rev := [internConst(St, E),..Rev!];
    };
    valis reverse(Rev!)
  }

  buildLitMap:(cons[data]) => map[integer, data].
  buildLitMap(Lits) => valof{
    Mp = ref ({}:map[integer, data]);
    Ix := 0;
    for L in Lits do {
      Mp := (Mp!)[Ix! -> L];
      Ix := Ix! + 1;
    };
    valis Mp!
  }

  dropN:(cons[data], integer) => cons[data].
  dropN(L, 0) => L.
  dropN([], _) => [].
  dropN([_,..T], K) => dropN(T, K - 1).

  countBlockIns:(cons[data]) => integer.
  countBlockIns(Elems) => let{.
    cnt([], N) => N.
    cnt([.intgr(Op),..Rest], N) => cnt(dropN(Rest, size(opFormat(Op))), N + 1).
    cnt([Bad,.._], N) => valof{
      reportTrap("bincode: unexpected code element $(Bad)");
      valis N
    }.
  .} in cnt(Elems, 0).

  encodeBlock:(binState, map[integer, data], cons[data], byteBuf){}.
  encodeBlock(St, LitMap, Elems, Buf){
    pushULeb(Buf, countBlockIns(Elems));
    Cur := Elems;
    while [.intgr(Op),..Rest] .= Cur! do {
      pushByte(Buf, Op);
      Cur := Rest;
      for FmtCh in (opFormat(Op)::cons[char]) do {
        if [Elem,..Rem] .= Cur! then {
          Cur := Rem;
          encodeOperand(St, LitMap, FmtCh, Elem, Buf);
        } else {
          reportTrap("bincode: truncated instruction operands for op $(Op)");
        }
      }
    };
    if [Bad,.._] .= Cur! then {
      reportTrap("bincode: unexpected code element $(Bad)");
    }
  }

  encodeOperand:(binState, map[integer, data], char, data, byteBuf){}.
  encodeOperand(St, LitMap, FmtCh, Elem, Buf){
    case FmtCh in {
      | `s` do encodeLitOp(St, LitMap, Elem, Buf)
      | `l` do encodeLitOp(St, LitMap, Elem, Buf)
      | `v` do encodeSLebOp(Elem, Buf)
      | `o` do encodeSLebOp(Elem, Buf)
      | `p` do encodeSLebOp(Elem, Buf)
      | `m` do encodeSLebOp(Elem, Buf)
      | `a` do encodeSLebOp(Elem, Buf)
      | `i` do encodeSLebOp(Elem, Buf)
      | `V` do encodeLocalsOp(Elem, Buf)
      | `O` do encodeLocalsOp(Elem, Buf)
      | `P` do encodeLocalsOp(Elem, Buf)
      | `g` do {
          if .strg(Nm) .= Elem then {
            pushULeb(Buf, internGlb(St, Nm));
          } else {
            reportTrap("bincode: expected global string, got $(Elem)");
          }
        }
      | `e` do {
          if .strg(Nm) .= Elem then {
            pushULeb(Buf, internEsc(St, Nm));
          } else {
            reportTrap("bincode: expected escape string, got $(Elem)");
          }
        }
      | `b` do {
          if .intgr(Lvl) .= Elem then {
            pushULeb(Buf, Lvl);
          } else {
            reportTrap("bincode: expected break level, got $(Elem)");
          }
        }
      | `k` do {
          if .term(_, SubElems) .= Elem then {
            encodeBlock(St, LitMap, SubElems, Buf);
          } else {
            reportTrap("bincode: expected block tuple, got $(Elem)");
          }
        }
      | _ default do {
          reportTrap("bincode: unknown operand format $(FmtCh)");
        }
    }
  }

  encodeLitOp:(binState, map[integer, data], data, byteBuf){}.
  encodeLitOp(St, LitMap, .intgr(LIdx), Buf){
    if Lit ?= LitMap[LIdx] then {
      pushULeb(Buf, internConst(St, Lit));
    } else {
      reportTrap("bincode: literal index $(LIdx) out of range");
    }
  }
  encodeLitOp(_, _, Elem, _){
    reportTrap("bincode: expected literal index, got $(Elem)");
  }

  encodeSLebOp:(data, byteBuf){}.
  encodeSLebOp(.intgr(V), Buf){
    pushSLeb(Buf, V);
  }
  encodeSLebOp(Elem, _){
    reportTrap("bincode: expected integer operand, got $(Elem)");
  }

  encodeLocalsOp:(data, byteBuf){}.
  encodeLocalsOp(.term(_, Vs), Buf){
    pushULeb(Buf, size(Vs));
    for V in Vs do {
      encodeSLebOp(V, Buf);
    }
  }
  encodeLocalsOp(Elem, _){
    reportTrap("bincode: expected local list, got $(Elem)");
  }

  hasSoftPolicy:(cons[data]) => boolean.
  hasSoftPolicy([]) => .false.
  hasSoftPolicy([.strg("soft"),.._]) => .true.
  hasSoftPolicy([_,..Rest]) => hasSoftPolicy(Rest).

  policyByte:(data) => integer.
  policyByte(.term(_, Pols)) => hasSoftPolicy(Pols) ?? 1 || 0.
  policyByte(_) default => 0.

  pushRefList:(byteBuf, cons[integer]){}.
  pushRefList(Buf, Idxs){
    for Ix in Idxs do {
      pushByte(Buf, dtRef);
      pushULeb(Buf, Ix);
    }
  }

  concreteVersion:(string, version) => string.
  concreteVersion(Nm, .vers(V)) where V ~= "" && V ~= "*" => V.
  concreteVersion(Nm, V) => valof{
    reportTrap("bincode: package #(Nm) requires a concrete version, got $(V)");
    valis ""
  }.

  public encodeBinPkg:(pkg, integer, cons[pkg], cons[data]) => cons[integer].
  encodeBinPkg(.pkg(PkgNm, PkgVer), OpSig, Imports, AssemDefs) => valof{
    PkgVerStr = concreteVersion(PkgNm, PkgVer);
    St = newState();

    PkgNmIdx = internStr(St.bt, PkgNm);
    PkgVerIdx = internStr(St.bt, PkgVerStr);

    ImpRev = ref ([]:cons[(integer, integer)]);
    for .pkg(INm, IVer) in Imports do {
      NmIdx = internStr(St.bt, INm);
      VrIdx = internStr(St.bt, IVer::string);
      ImpRev := [(NmIdx, VrIdx),..ImpRev!];
    };
    ImpPairs = reverse(ImpRev!);

    -- Pass 1: register struct and type constructor indices in LABELS.
    for Def in AssemDefs do {
      case Def in {
        | .term("struct", [.symb(Lbl), _, .intgr(Ix)]) do {
            _ = internLbl(St.bt, Lbl, Ix);
          }
        | .term("type", [_, _, .term(_, Entries)]) do {
            for Entry in Entries do {
              if .term(_, [.symb(Lbl), .intgr(Ix)]) .= Entry then {
                _ = internLbl(St.bt, Lbl, Ix);
              }
            }
          }
        | _ default do {}
      }
    };

    -- Pass 2: encode methods into MtdBuf.
    MtdBuf = newBuf();
    MtdCnt := 0;
    for Def in AssemDefs do {
      if .term("code", [.symb(Lbl), PolTpl, _, .intgr(LclCnt), .term(_, Lits), .term(_, CodeElems), _]) .= Def then {
        LIdx = internLbl(St.bt, Lbl, -1);
        pushULeb(MtdBuf, LIdx);
        pushByte(MtdBuf, policyByte(PolTpl));
        pushULeb(MtdBuf, LclCnt);
        LitMap = buildLitMap(Lits);
        encodeBlock(St, LitMap, CodeElems, MtdBuf);
        MtdCnt := MtdCnt! + 1;
      }
    };

    StrSec = emitStringsSec(St.bt);
    LblSec = emitLabelsSec(St.bt);

    PkgInfoSec = newBuf();
    pushU64(PkgInfoSec, OpSig);
    pushULeb(PkgInfoSec, PkgNmIdx);
    pushULeb(PkgInfoSec, PkgVerIdx);

    ImpSec = newBuf();
    pushULeb(ImpSec, size(ImpPairs));
    for (NmIdx, VrIdx) in ImpPairs do {
      pushULeb(ImpSec, NmIdx);
      pushULeb(ImpSec, VrIdx);
    };

    EscSec = newBuf();
    pushULeb(EscSec, St.escCnt!);
    for NmIdx in reverse(St.escRev!) do pushULeb(EscSec, NmIdx);

    GlbSec = newBuf();
    pushULeb(GlbSec, St.glbCnt!);
    for (NmIdx, InitLblIdx) in reverse(St.glbRev!) do {
      pushULeb(GlbSec, NmIdx);
      pushULeb(GlbSec, InitLblIdx);
    };

    ValSec = newBuf();
    pushULeb(ValSec, St.cstCnt!);
    for C in reverse(St.cstRev!) do {
      case C in {
        | .kInt(I) do { pushByte(ValSec, dtInt); pushSLeb(ValSec, I); }
        | .kFlt(Bits) do { pushByte(ValSec, dtFlt); pushU64(ValSec, Bits); }
        | .kChr(Cp) do { pushByte(ValSec, dtChr); pushULeb(ValSec, Cp); }
        | .kStr(SIdx) do { pushByte(ValSec, dtStr); pushULeb(ValSec, SIdx); }
        | .kLbl(LIdx) do { pushByte(ValSec, dtLbl); pushULeb(ValSec, LIdx); }
        | .kBig(SIdx) do { pushByte(ValSec, dtBig); pushULeb(ValSec, SIdx); }
        | .kTuple(Args) do {
            pushByte(ValSec, dtTuple);
            pushULeb(ValSec, size(Args));
            pushRefList(ValSec, Args);
          }
        | .kTerm(LIdx, Args) do {
            pushByte(ValSec, dtTerm);
            pushULeb(ValSec, LIdx);
            pushRefList(ValSec, Args);
          }
        | .kClos(LIdx, EIdx) do {
            pushByte(ValSec, dtClos);
            pushULeb(ValSec, LIdx);
            pushByte(ValSec, dtRef);
            pushULeb(ValSec, EIdx);
          }
        | .kList(Els) do {
            pushByte(ValSec, dtList);
            pushULeb(ValSec, size(Els));
            pushRefList(ValSec, Els);
          }
      }
    };

    Out = newBuf();
    SecCnt = (MtdCnt! > 0) ?? 8 || 7;
    pushHeader(Out, [0x53,0x54,0x43,0x4f], 0, SecCnt);
    wrapSection(Out, secStrings, StrSec);
    wrapSection(Out, secLabels, LblSec);
    wrapSection(Out, secPkgInfo, PkgInfoSec);
    wrapSection(Out, secImports, ImpSec);
    wrapSection(Out, secEscapes, EscSec);
    wrapSection(Out, secGlobals, GlbSec);
    wrapSection(Out, secValues, ValSec);
    if MtdCnt! > 0 then {
      CodeSec = newBuf();
      pushULeb(CodeSec, MtdCnt!);
      appendRev(reverse(MtdBuf.rev!), CodeSec);
      wrapSection(Out, secCode, CodeSec);
    };
    valis bufBytes(Out)
  }
}
