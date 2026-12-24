star.compiler.bindata{
  import star.
  import star.compiler.data.
  import star.compiler.errors.
  import star.compiler.ltipe.

  -- Shared container and data codec for STMS/STMN/STCO v1.

  public binFormatVersion:integer.
  binFormatVersion = 1.

  public secStrings:integer.
  secStrings = 1.
  public secLabels:integer.
  secLabels = 2.
  public secData:integer.
  secData = 3.
  public secValues:integer.
  secValues = 4.
  public secPkgInfo:integer.
  secPkgInfo = 15.
  public secManSignatures:integer.
  secManSignatures = 16.
  public secImports:integer.
  secImports = 16.
  public secEscapes:integer.
  secEscapes = 17.
  public secGlobals:integer.
  secGlobals = 18.
  public secCode:integer.
  secCode = 19.
  public secDebug:integer.
  secDebug = 20.

  public dtVoid:integer.
  dtVoid = 0.
  public dtInt:integer.
  dtInt = 1.
  public dtFlt:integer.
  dtFlt = 2.
  public dtChr:integer.
  dtChr = 3.
  public dtStr:integer.
  dtStr = 4.
  public dtBig:integer.
  dtBig = 5.
  public dtLbl:integer.
  dtLbl = 6.
  public dtEnum:integer.
  dtEnum = 7.
  public dtTuple:integer.
  dtTuple = 8.
  public dtTerm:integer.
  dtTerm = 9.
  public dtList:integer.
  dtList = 10.
  public dtClos:integer.
  dtClos = 11.
  public dtRef:integer.
  dtRef = 12.

  public byteBuf ::= byteBuf{
    rev: ref cons[integer].
    len: ref integer.
  }.

  public newBuf:() => byteBuf.
  newBuf() => byteBuf{ rev = ref ([]:cons[integer]). len = ref 0. }.

  public pushByte:(byteBuf, integer){}.
  pushByte(B, V){
    B.rev := [V .&. 0xff,..B.rev!];
    B.len := B.len! + 1;
  }

  public pushU16:(byteBuf, integer){}.
  pushU16(B, V){
    pushByte(B, V .&. 0xff);
    pushByte(B, (V .>>. 8) .&. 0xff);
  }

  public pushU64:(byteBuf, integer){}.
  pushU64(B, V){
    pushByte(B, V .&. 0xff);
    pushByte(B, (V .>>. 8) .&. 0xff);
    pushByte(B, (V .>>. 16) .&. 0xff);
    pushByte(B, (V .>>. 24) .&. 0xff);
    pushByte(B, (V .>>. 32) .&. 0xff);
    pushByte(B, (V .>>. 40) .&. 0xff);
    pushByte(B, (V .>>. 48) .&. 0xff);
    pushByte(B, (V .>>. 56) .&. 0xff);
  }

  public pushULeb:(byteBuf, integer){}.
  pushULeb(B, N0){
    if N0 < 0 then {
      reportTrap("bindata: negative unsigned LEB128 value $(N0)");
    } else {
      N := N0;
      while N! >= 0x80 do {
        pushByte(B, (N! .&. 0x7f) .|. 0x80);
        N := N! .>>. 7;
      };
      pushByte(B, N! .&. 0x7f);
    }
  }

  public pushSLeb:(byteBuf, integer){}.
  pushSLeb(B, N0){
    N := N0;
    Done := .false;
    while ~Done! do {
      Byte = N! .&. 0x7f;
      Next = N! .>>>. 7;
      Sign = Byte .&. 0x40;
      if (Next == 0 && Sign == 0) || (Next == -1 && Sign ~= 0) then {
        pushByte(B, Byte);
        Done := .true;
      } else {
        pushByte(B, Byte .|. 0x80);
        N := Next;
      }
    }
  }

  utf8CharLen:(integer) => integer.
  utf8CharLen(Cp) where Cp < 0x80 => 1.
  utf8CharLen(Cp) where Cp < 0x800 => 2.
  utf8CharLen(Cp) where Cp < 0x10000 => 3.
  utf8CharLen(_) default => 4.

  public pushUtf8:(byteBuf, string){}.
  pushUtf8(B, S){
    Chrs = S::cons[char];
    ByteLen := 0;
    for Ch in Chrs do {
      ByteLen := ByteLen! + utf8CharLen(Ch::integer);
    };
    pushULeb(B, ByteLen!);
    for Ch in Chrs do {
      Cp = Ch::integer;
      if Cp < 0x80 then {
        pushByte(B, Cp);
      } else if Cp < 0x800 then {
        pushByte(B, 0xc0 .|. (Cp .>>. 6));
        pushByte(B, 0x80 .|. (Cp .&. 0x3f));
      } else if Cp < 0x10000 then {
        pushByte(B, 0xe0 .|. (Cp .>>. 12));
        pushByte(B, 0x80 .|. ((Cp .>>. 6) .&. 0x3f));
        pushByte(B, 0x80 .|. (Cp .&. 0x3f));
      } else {
        pushByte(B, 0xf0 .|. (Cp .>>. 18));
        pushByte(B, 0x80 .|. ((Cp .>>. 12) .&. 0x3f));
        pushByte(B, 0x80 .|. ((Cp .>>. 6) .&. 0x3f));
        pushByte(B, 0x80 .|. (Cp .&. 0x3f));
      }
    }
  }

  public appendRev:(cons[integer], byteBuf){}.
  appendRev([], _) do {}.
  appendRev([B,..Bs], Out){
    pushByte(Out, B);
    appendRev(Bs, Out);
  }

  public bufBytes:(byteBuf) => cons[integer].
  bufBytes(B) => reverse(B.rev!).

  public pushHeader:(byteBuf, cons[integer], integer, integer){}.
  pushHeader(Out, Magic, Flags, SecCnt){
    for M in Magic do pushByte(Out, M);
    pushU16(Out, binFormatVersion);
    pushU16(Out, Flags);
    pushULeb(Out, SecCnt);
  }

  public wrapSection:(byteBuf, integer, byteBuf){}.
  wrapSection(Out, SecId, Payload){
    pushByte(Out, SecId);
    pushULeb(Out, Payload.len!);
    appendRev(reverse(Payload.rev!), Out);
  }

  public binTables ::= binTables{
    strMap: ref map[string, integer].
    strCnt: ref integer.
    strRev: ref cons[string].
    lblMap: ref map[termLbl, (integer, integer)].
    lblCnt: ref integer.
    lblByIdx: ref map[integer, (integer, integer, integer)].
  }.

  public newBinTables:() => binTables.
  newBinTables() => binTables{
    strMap = ref ({}:map[string, integer]).
    strCnt = ref 0.
    strRev = ref ([]:cons[string]).
    lblMap = ref ({}:map[termLbl, (integer, integer)]).
    lblCnt = ref 0.
    lblByIdx = ref ({}:map[integer, (integer, integer, integer)]).
  }.

  public internStr:(binTables, string) => integer.
  internStr(Bt, S) => valof{
    if Ix ?= (Bt.strMap!)[S] then {
      valis Ix
    } else {
      Ix = Bt.strCnt!;
      Bt.strCnt := Ix + 1;
      Bt.strMap := (Bt.strMap!)[S -> Ix];
      Bt.strRev := [S,..Bt.strRev!];
      valis Ix
    }
  }

  -- Interns label; merges ctorIndex >= 0 over -1.
  public internLbl:(binTables, termLbl, integer) => integer.
  internLbl(Bt, .tLbl(Nm, Ar), CtorIx) => valof{
    Lbl = .tLbl(Nm, Ar);
    NmIdx = internStr(Bt, Nm);
    if (Ix, OldIx) ?= (Bt.lblMap!)[Lbl] then {
      if CtorIx >= 0 && OldIx < 0 then {
        Bt.lblMap := (Bt.lblMap!)[Lbl -> (Ix, CtorIx)];
        Bt.lblByIdx := (Bt.lblByIdx!)[Ix -> (NmIdx, Ar, CtorIx)];
      };
      valis Ix
    } else {
      Ix = Bt.lblCnt!;
      Bt.lblCnt := Ix + 1;
      Bt.lblMap := (Bt.lblMap!)[Lbl -> (Ix, CtorIx)];
      Bt.lblByIdx := (Bt.lblByIdx!)[Ix -> (NmIdx, Ar, CtorIx)];
      valis Ix
    }
  }

  public emitStringsSec:(binTables) => byteBuf.
  emitStringsSec(Bt) => valof{
    S = newBuf();
    pushULeb(S, Bt.strCnt!);
    for Str in reverse(Bt.strRev!) do {
      pushUtf8(S, Str);
    };
    valis S
  }

  public emitLabelsSec:(binTables) => byteBuf.
  emitLabelsSec(Bt) => valof{
    S = newBuf();
    Cnt = Bt.lblCnt!;
    pushULeb(S, Cnt);
    Ix := 0;
    while Ix! < Cnt do {
      if (NmIdx, Ar, CtorIx) ?= (Bt.lblByIdx!)[Ix!] then {
        pushULeb(S, NmIdx);
        pushULeb(S, Ar);
        pushSLeb(S, CtorIx);
      };
      Ix := Ix! + 1;
    };
    valis S
  }

  isTupleName:(string) => boolean.
  isTupleName(Op) => _str_start("()", Op).

  public encodeDataVal:(binTables, byteBuf, data){}.
  encodeDataVal(Bt, Buf, D){
    case D in {
      | .intgr(I) do { pushByte(Buf, dtInt); pushSLeb(Buf, I); }
      | .flot(F) do { pushByte(Buf, dtFlt); pushU64(Buf, _float_bits(F)); }
      | .chr(C) do { pushByte(Buf, dtChr); pushULeb(Buf, C::integer); }
      | .strg(S) do { pushByte(Buf, dtStr); pushULeb(Buf, internStr(Bt, S)); }
      | .bigi(B) do { pushByte(Buf, dtBig); pushULeb(Buf, internStr(Bt, B::string)); }
      | .symb(Lbl) do { pushByte(Buf, dtLbl); pushULeb(Buf, internLbl(Bt, Lbl, -1)); }
      | .term("[]", Els) do {
          pushByte(Buf, dtList);
          pushULeb(Buf, size(Els));
          for E in Els do encodeDataVal(Bt, Buf, E);
        }
      | .term(Op, Args) where isTupleName(Op) do {
          pushByte(Buf, dtTuple);
          pushULeb(Buf, size(Args));
          for A in Args do encodeDataVal(Bt, Buf, A);
        }
      | .term(Op, Args) do {
          LIdx = internLbl(Bt, .tLbl(Op, size(Args)), -1);
          pushByte(Buf, dtTerm);
          pushULeb(Buf, LIdx);
          for A in Args do encodeDataVal(Bt, Buf, A);
        }
      | .clos(Lbl, Env, _) do {
          LIdx = internLbl(Bt, Lbl, -1);
          pushByte(Buf, dtClos);
          pushULeb(Buf, LIdx);
          encodeDataVal(Bt, Buf, Env);
        }
    }
  }

  public encodeMessage:(data) => cons[integer].
  encodeMessage(D) => valof{
    Bt = newBinTables();
    DataBuf = newBuf();
    encodeDataVal(Bt, DataBuf, D);
    StrSec = emitStringsSec(Bt);
    Out = newBuf();
    if Bt.lblCnt! > 0 then {
      LblSec = emitLabelsSec(Bt);
      pushHeader(Out, [0x53,0x54,0x4d,0x53], 0, 3);
      wrapSection(Out, secStrings, StrSec);
      wrapSection(Out, secLabels, LblSec);
      wrapSection(Out, secData, DataBuf);
    } else {
      pushHeader(Out, [0x53,0x54,0x4d,0x53], 0, 2);
      wrapSection(Out, secStrings, StrSec);
      wrapSection(Out, secData, DataBuf);
    };
    valis bufBytes(Out)
  }

  -- Decoder primitives
  public rdU8:raises exception |= (cons[integer]) => (integer, cons[integer]).
  rdU8([B,..R]) => (B, R).
  rdU8([]) => throw .exception("unexpected EOF in binary stream").

  public rdU16:raises exception |= (cons[integer]) => (integer, cons[integer]).
  rdU16(In0) => valof{
    (B0, In1) = rdU8(In0);
    (B1, In2) = rdU8(In1);
    valis (B0 .|. (B1 .<<. 8), In2)
  }

  public rdU64:raises exception |= (cons[integer]) => (integer, cons[integer]).
  rdU64(In0) => valof{
    Val = ref 0;
    Cur = ref In0;
    Shift = ref 0;
    while Shift! < 64 do {
      (B, Next) = rdU8(Cur!);
      Val := Val! .|. (B .<<. Shift!);
      Cur := Next;
      Shift := Shift! + 8;
    };
    valis (Val!, Cur!)
  }

  public rdULeb:raises exception |= (cons[integer]) => (integer, cons[integer]).
  rdULeb(In0) => valof{
    Res = ref 0;
    Shift = ref 0;
    Cur = ref In0;
    Done = ref .false;
    while ~Done! do {
      (B, Next) = rdU8(Cur!);
      Cur := Next;
      Res := Res! .|. ((B .&. 0x7f) .<<. Shift!);
      if (B .&. 0x80) == 0 then {
        Done := .true;
      } else {
        Shift := Shift! + 7;
      };
    };
    valis (Res!, Cur!)
  }

  public rdSLeb:raises exception |= (cons[integer]) => (integer, cons[integer]).
  rdSLeb(In0) => valof{
    Res = ref 0;
    Shift = ref 0;
    Cur = ref In0;
    Last = ref 0;
    Done = ref .false;
    while ~Done! do {
      (B, Next) = rdU8(Cur!);
      Cur := Next;
      Last := B;
      Res := Res! .|. ((B .&. 0x7f) .<<. Shift!);
      Shift := Shift! + 7;
      if (B .&. 0x80) == 0 then {
        Done := .true;
      };
    };
    if Shift! < 64 && (Last! .&. 0x40) ~= 0 then {
      Res := Res! .|. ((.~.0) .<<. Shift!);
    };
    valis (Res!, Cur!)
  }

  public rdSkipN:raises exception |= (cons[integer], integer) => cons[integer].
  rdSkipN(In, 0) => In.
  rdSkipN([_,..R], N) where N > 0 => rdSkipN(R, N - 1).
  rdSkipN([], _) => throw .exception("truncated binary section").

  public rdTakeN:raises exception |= (cons[integer], integer) => (cons[integer], cons[integer]).
  rdTakeN(In0, N) => valof{
    Rev = ref ([]:cons[integer]);
    Cur = ref In0;
    K = ref N;
    while K! > 0 do {
      (B, Next) = rdU8(Cur!);
      Rev := [B,..Rev!];
      Cur := Next;
      K := K! - 1;
    };
    valis (reverse(Rev!), Cur!)
  }

  public rdUtf8:raises exception |= (cons[integer]) => (string, cons[integer]).
  rdUtf8(In0) => valof{
    (Len, In1) = rdULeb(In0);
    (Bytes, Rest) = rdTakeN(In1, Len);
    Chrs = ref ([]:cons[char]);
    Cur = ref Bytes;
    while [B0,..R1] .= Cur! do {
      if B0 < 0x80 then {
        Chrs := [B0::char,..Chrs!];
        Cur := R1;
      } else if (B0 .&. 0xe0) == 0xc0 then {
        (B1, R2) = rdU8(R1);
        Cp = ((B0 .&. 0x1f) .<<. 6) .|. (B1 .&. 0x3f);
        Chrs := [Cp::char,..Chrs!];
        Cur := R2;
      } else if (B0 .&. 0xf0) == 0xe0 then {
        (B1, R2) = rdU8(R1);
        (B2, R3) = rdU8(R2);
        Cp = ((B0 .&. 0x0f) .<<. 12) .|. ((B1 .&. 0x3f) .<<. 6) .|. (B2 .&. 0x3f);
        Chrs := [Cp::char,..Chrs!];
        Cur := R3;
      } else {
        (B1, R2) = rdU8(R1);
        (B2, R3) = rdU8(R2);
        (B3, R4) = rdU8(R3);
        Cp = ((B0 .&. 0x07) .<<. 18) .|. ((B1 .&. 0x3f) .<<. 12) .|. ((B2 .&. 0x3f) .<<. 6) .|. (B3 .&. 0x3f);
        Chrs := [Cp::char,..Chrs!];
        Cur := R4;
      };
    };
    valis (reverse(Chrs!)::string, Rest)
  }

  public rdHeader:raises exception |= (cons[integer], cons[integer]) => (integer, integer, cons[integer]).
  rdHeader([M0,M1,M2,M3,..In0], [E0,E1,E2,E3]) where M0==E0 && M1==E1 && M2==E2 && M3==E3 => valof{
    (Ver, In1) = rdU16(In0);
    if Ver ~= binFormatVersion then
      throw .exception("unsupported binary format version $(Ver)");
    (Flags, In2) = rdU16(In1);
    (SecCnt, In3) = rdULeb(In2);
    valis (Flags, SecCnt, In3)
  }
  rdHeader(_, _) => throw .exception("invalid binary container magic").

  public rdStringsSec:raises exception |= (cons[integer]) => map[integer, string].
  rdStringsSec(In0) => valof{
    (Cnt, In1) = rdULeb(In0);
    Strs = ref ({}:map[integer, string]);
    Cur = ref In1;
    Ix = ref 0;
    while Ix! < Cnt do {
      (S, Next) = rdUtf8(Cur!);
      Strs := (Strs!)[Ix! -> S];
      Cur := Next;
      Ix := Ix! + 1;
    };
    valis Strs!
  }

  public rdLabelsSec:raises exception |= (cons[integer]) => map[integer, (integer, integer, integer)].
  rdLabelsSec(In0) => valof{
    (Cnt, In1) = rdULeb(In0);
    Lbls = ref ({}:map[integer, (integer, integer, integer)]);
    Cur = ref In1;
    Ix = ref 0;
    while Ix! < Cnt do {
      (NmIdx, R1) = rdULeb(Cur!);
      (Ar, R2) = rdULeb(R1);
      (CtorIx, R3) = rdSLeb(R2);
      Lbls := (Lbls!)[Ix! -> (NmIdx, Ar, CtorIx)];
      Cur := R3;
      Ix := Ix! + 1;
    };
    valis Lbls!
  }

  public strAt:raises exception |= (map[integer, string], integer) => string.
  strAt(Strs, Ix) => valof{
    if S ?= Strs[Ix] then {
      valis S
    } else {
      throw .exception("binary string index $(Ix) out of bounds")
    }
  }

  public lblAt:raises exception |= (map[integer, (integer, integer, integer)], map[integer, string], integer) => termLbl.
  lblAt(Lbls, Strs, Ix) => valof{
    if (NmIdx, Ar, _) ?= Lbls[Ix] then {
      valis .tLbl(strAt(Strs, NmIdx), Ar)
    } else {
      throw .exception("binary label index $(Ix) out of bounds")
    }
  }

  rdDataList:raises exception |= (cons[integer], integer, map[integer, string], map[integer, (integer, integer, integer)]) => (cons[data], cons[integer]).
  rdDataList(In0, Cnt, Strs, Lbls) => valof{
    Rev = ref ([]:cons[data]);
    Cur = ref In0;
    Ix = ref 0;
    while Ix! < Cnt do {
      (El, Next) = rdDataVal(Cur!, Strs, Lbls);
      Rev := [El,..Rev!];
      Cur := Next;
      Ix := Ix! + 1;
    };
    valis (reverse(Rev!), Cur!)
  }

  public rdDataVal:raises exception |= (cons[integer], map[integer, string], map[integer, (integer, integer, integer)]) => (data, cons[integer]).
  rdDataVal(In0, Strs, Lbls) => valof{
    (Tag, In1) = rdU8(In0);
    if Tag == dtInt then {
      (V, Rest) = rdSLeb(In1);
      valis (.intgr(V), Rest)
    } else if Tag == dtFlt then {
      (Bits, Rest) = rdU64(In1);
      valis (.flot(_bits_float(Bits)), Rest)
    } else if Tag == dtChr then {
      (Cp, Rest) = rdULeb(In1);
      valis (.chr(Cp::char), Rest)
    } else if Tag == dtStr then {
      (SIdx, Rest) = rdULeb(In1);
      valis (.strg(strAt(Strs, SIdx)), Rest)
    } else if Tag == dtBig then {
      (SIdx, Rest) = rdULeb(In1);
      valis (.bigi(strAt(Strs, SIdx)::bigint), Rest)
    } else if Tag == dtLbl then {
      (LIdx, Rest) = rdULeb(In1);
      valis (.symb(lblAt(Lbls, Strs, LIdx)), Rest)
    } else if Tag == dtTuple then {
      (Ar, R1) = rdULeb(In1);
      (Els, Rest) = rdDataList(R1, Ar, Strs, Lbls);
      valis (.term("()$(Ar)", Els), Rest)
    } else if Tag == dtTerm then {
      (LIdx, R1) = rdULeb(In1);
      case lblAt(Lbls, Strs, LIdx) in {
        | .tLbl(Nm, Ar) do {
            (Els, Rest) = rdDataList(R1, Ar, Strs, Lbls);
            valis (.term(Nm, Els), Rest)
          }
      }
    } else if Tag == dtList then {
      (Cnt, R1) = rdULeb(In1);
      (Els, Rest) = rdDataList(R1, Cnt, Strs, Lbls);
      valis (.term("[]", Els), Rest)
    } else if Tag == dtClos then {
      (LIdx, R1) = rdULeb(In1);
      Lbl = lblAt(Lbls, Strs, LIdx);
      (Env, Rest) = rdDataVal(R1, Strs, Lbls);
      valis (.clos(Lbl, Env, .vdTipe), Rest)
    } else {
      throw .exception("unsupported binary data tag $(Tag)")
    }
  }

  public decodeMessage:raises exception |= (cons[integer]) => data.
  decodeMessage(Bytes) => valof{
    (_, SecCnt, In0) = rdHeader(Bytes, [0x53,0x54,0x4d,0x53]);
    Strs = ref ({}:map[integer, string]);
    Lbls = ref ({}:map[integer, (integer, integer, integer)]);
    Result = ref (.strg(""):data);
    HasData = ref .false;
    Cur = ref In0;
    SIx = ref 0;
    while SIx! < SecCnt do {
      (SecId, R1) = rdU8(Cur!);
      (SecLen, R2) = rdULeb(R1);
      Next = rdSkipN(R2, SecLen);
      if SecId == secStrings then {
        Strs := rdStringsSec(R2);
      } else if SecId == secLabels then {
        Lbls := rdLabelsSec(R2);
      } else if SecId == secData then {
        (D, _) = rdDataVal(R2, Strs!, Lbls!);
        Result := D;
        HasData := .true;
      };
      Cur := Next;
      SIx := SIx! + 1;
    };
    if ~HasData! then
      throw .exception("missing DATA section in STMS message");
    valis Result!
  }
}
