star.compiler.lexer{
  import star.
  import star.compiler.operators.
  import star.compiler.errors.
  import star.compiler.location.
  import star.compiler.misc.
  import star.compiler.token.
  import star.pkg.

  -- The Star compiler lexer
  public allTokens:(tokenState) => cons[token].
  allTokens(St) where (Stx,Toks) .= allTks(St) => Toks.

  allTks:(tokenState)=>(tokenState,cons[token]).
  allTks(St) => let{.
    allToks(Strm,SoFr) where (Nx,.some(Tk)).=nextToken(Strm) => allToks(Nx,[Tk,..SoFr]).
    allToks(Strm,SoFr) default => (Strm,reverse([.endTok(makeLoc(Strm,Strm)),..SoFr])).
  .} in allToks(St,[]).

  public nextToken:(tokenState) => (tokenState,option[token]).
  nextToken(St) => nxTok(skipToNx(St)).

  nxTok:(tokenState) => (tokenState,option[token]).
  nxTok(St) where (Nx,.some(Chr)) .= nextChr(St) =>
    nxxTok(Chr,Nx,St).
  nxTok(St) default => (St,.none).

  nxxTok:(char,tokenState,tokenState) => (tokenState,option[token]).
  nxxTok(`0`,St,St0) where (Nx,.some(Ch)).=nextChr(St) => let{
    numericTok(`x`,St1) where (Nxt,.some(Hx)) .= hexChars(Nx,0) =>
      (Nxt,.some(.tok(makeLoc(St0,Nxt),.intTok(Hx)))).
    numericTok(`c`,St1) where (Nxt,.some(ChC)) .= charRef(St1) =>
      (Nxt,.some(.tok(makeLoc(St0,Nxt),.intTok(ChC::integer)))).
    numericTok(`b`,St1) => valof{
      (Nxt,.some(Bg)) = readNatural(St1,[]);
      valis (Nxt,.some(.tok(makeLoc(St0,Nx),.bigTok(asBig(Bg)))))
    }.
    numericTok(_,_) default => readNumber(St0).
  } in numericTok(Ch,Nx).
  nxxTok(`0`,St,St0) where (Nx,.some(Ch)).=nextChr(St) =>
    case Ch in {
    | `x` => valof{
      (Nxt,.some(Hx)) = hexChars(Nx,0);
      valis (Nxt,.some(.tok(makeLoc(St0,Nxt),.intTok(Hx))))
    }
    | `c` => valof{
      (Nxt,.some(ChC)) = charRef(Nx);
      valis (Nxt,.some(.tok(makeLoc(St0,Nxt),.intTok(ChC::integer))))
    }
    | `b` => valof{
      (Nxt,.some(Bg)) = readNatural(Nx,[]);
      valis (Nxt,.some(.tok(makeLoc(St0,Nx),.bigTok(asBig(Bg)))))
    }
    }.
  nxxTok(`1`,_,St0) => readNumber(St0).
  nxxTok(`2`,_,St0) => readNumber(St0).
  nxxTok(`3`,_,St0) => readNumber(St0).
  nxxTok(`4`,_,St0) => readNumber(St0).
  nxxTok(`5`,_,St0) => readNumber(St0).
  nxxTok(`6`,_,St0) => readNumber(St0).
  nxxTok(`7`,_,St0) => readNumber(St0).
  nxxTok(`8`,_,St0) => readNumber(St0).
  nxxTok(`9`,_,St0) => readNumber(St0).
  nxxTok(`'`,St,St0) where (Nxt,.some(Id)) .= readQuoted(St,`'`,[]) =>
    (Nxt,.some(.tok(makeLoc(St0,Nxt),.idQTok(Id)))).
  nxxTok(`\"`,St,St0) where Nx ?= lookingAt(St,[`\"`,`\"`]) => stringBlob(Nx,St0,[]).
  nxxTok(`\"`,St,St0) where (Nxt,.some(Str)) .= readString(St,St0,[]) =>
    (Nxt,.some(.tok(makeLoc(St0,Nxt),.strTok(Str)))).
  nxxTok(`\``,St,St0) where
      (St1,.some(ChC)) .= charRef(St) &&
      Stx ?= lookingAt(St1,[`\``]) =>
    (Stx,.some(.tok(makeLoc(St0,Stx),.chrTok(ChC)))).
  nxxTok(`.`,St,St0) where (Nx,.some(`\n`)) .= nextChr(St) =>
    (Nx,.some(.tok(makeLoc(St0,Nx),.idTok(". ")))).
  nxxTok(`.`,St,St0) where (Nx,.some(`\t`)) .= nextChr(St) =>
    (Nx,.some(.tok(makeLoc(St0,Nx),.idTok(". ")))).
  nxxTok(Chr,St,St0) where Ld ?= first(Chr) => let{.
    graphFollow:(tokenState,string,(tokenState,option[token])) => (tokenState,option[token]).
    graphFollow(Strm,SoF,Deflt) where (Nx,.some(Ch)) .= nextChr(Strm) && SoF1 ?= follows(SoF,Ch) =>
      graphFollow(Nx,SoF1,finalist(SoF1,Nx,Deflt)).
    graphFollow(Strm,Id,Deflt) default => Deflt.

    finalist(SoFr,Str,Deflt) where final(SoFr) =>
      (Str,(.bkt(SoFr,Lbl,_,_,_) ?= isBracket(SoFr) ??
	.some(.tok(makeLoc(St0,Str),.lftTok(SoFr))) ||
	.bkt(_,Lbl,SoFr,_,_) ?= isBracket(SoFr) ??
	.some(.tok(makeLoc(St0,Str),.rgtTok(SoFr))) ||
	.some(.tok(makeLoc(St0,Str),.idTok(SoFr))))).
    finalist(_,_,Deflt) => Deflt.
  .} in graphFollow(St,Ld,finalist(Ld,St,(St,.none))).
  nxxTok(Chr,St,St0) where isIdentifierStart(Chr) => readIden(St,St0,[Chr]).
  nxxTok(Chr,St,St0) default => valof{
    reportError("illegal char in token: '$(Chr):c;'",.some(makeLoc(St,St0)));
    valis nextToken(St0)
  }.

  isIdentifierStart(Ch) => (Ch==`_` || isLetter(Ch)).

  readIden:(tokenState,tokenState,cons[char]) => (tokenState,option[token]).
  readIden(St,St0,SoF) where (Nx,.some(Chr)) .= nextChr(St) && (isIdentifierStart(Chr) || _isNdChar(Chr)) =>
    readIden(Nx,St0,[Chr,..SoF]).
  readIden(St,St0,SoF) default => (St,.some(.tok(makeLoc(St0,St),.idTok(reverse(SoF)::string)))).

  readQuoted:(tokenState,char,cons[char]) => (tokenState,option[string]).
  readQuoted(St,Qt,Chrs) where (Nx,.some(Qt)) .= nextChr(St) => (Nx,.some(reverse(Chrs)::string)).
  readQuoted(St,Qt,Chrs) where (Nx,.some(Ch)) .= charRef(St) => readQuoted(Nx,Qt,[Ch,..Chrs]).
  readQuoted(Nx,_,_) => (Nx,.none).

  readString:(tokenState,tokenState,cons[stringSegment]) => (tokenState,option[cons[stringSegment]]).
  readString(St,_,SoFar) where (Nx,.some(`\"`)) .= nextChr(St) => (Nx,.some(reverse(SoFar))).
  readString(St,St0,SoFar) where
      (Nx,.some(`$`)) .= nextChr(St) &&
	  (_,.some(`(`)) .= nextChr(Nx) &&
	      (St1,.some(Inter)) .= interpolation(Nx) => readString(St1,St0,[Inter,..SoFar]).
  readString(St,St0,SoFar) where
      (Nx,.some(`#`)) .= nextChr(St) &&
	  (_,.some(`\(`)) .= nextChr(Nx) &&
	      (St1,.some(Inter)) .= evaluation(Nx) => readString(St1,St0,[Inter,..SoFar]).
  readString(St,St0,SoFar) where (St1,.some(Seg)) .= readStr(St,St0,[]) =>
    readString(St1,St0,[.segment(makeLoc(St,St1),Seg),..SoFar]).
  readString(St,St0,SoFar) where atEof(St) => valof{
    reportError("unterminated string",.some(makeLoc(St0,St)));
    valis (St,.some(reverse(SoFar)))
  }

  readStr:(tokenState,tokenState,cons[char]) => (tokenState,option[string]).
  readStr(St,_,Chrs) where  `\"` ?= hedChar(St) => (St,.some(reverse(Chrs)::string)).
  readStr(St,_,Chrs) where _ ?= lookingAt(St,[`$`,`(`]) => (St,.some(reverse(Chrs)::string)).
  readStr(St,_,Chrs) where _ ?= lookingAt(St,[`#`,`(`]) => (St,.some(reverse(Chrs)::string)).
  readStr(St,St0,Chrs) where Nx ?= lookingAt(St,[`\n`]) => valof{
    reportError("unexpected new-line character",.some(makeLoc(St0,Nx)));
    valis (Nx,.some(reverse(Chrs)::string))
  }
  readStr(St,St0,Chrs) where (Nx,.some(Ch)) .= charRef(St) => readStr(Nx,St0,[Ch,..Chrs]).
  readStr(St,_,_) => (St,.none).

  interpolation:(tokenState) => (tokenState,option[stringSegment]).
  interpolation(St) where
      (St1,.some(Chr)) .= nextChr(St) &&
	  (St2,.some(Inter)) .= bracketCount(St,St1,Chr,[],[]) &&
	      (St3,.some(Format)) .= readFormat(St2) &&
		  (St4,IToks) .= allTks(interSt(St2,Inter)) =>
    (St3,.some(.interpolate(makeLoc(St,St3),IToks,Format))).

  evaluation:(tokenState) => (tokenState,option[stringSegment]).
  evaluation(St) where
    (St1,.some(Chr)) .= nextChr(St) &&
    (St2,.some(Inter)) .= bracketCount(St,St1,Chr,[],[]) &&
    (St3,IToks) .= allTks(interSt(St2,Inter)) =>
  (St2,.some(.evaluate(makeLoc(St,St2),IToks))).

  bracketCount:(tokenState,tokenState,char,cons[char],cons[char]) => (tokenState,option[string]).
  bracketCount(_,St1,Cl,[Cl],Chrs) => (St1,.some(reverse([Cl,..Chrs])::string)).
  bracketCount(_,St1,Cl,[Cl,..Stk],Chrs) where (St2,.some(Ch)).=nextChr(St1) =>
    bracketCount(St1,St2,Ch,Stk,[Cl,..Chrs]).
  bracketCount(_,St1,`(`,Stk,Chrs) where (St2,.some(Ch)).=nextChr(St1) =>
    bracketCount(St1,St2,Ch,[`)`,..Stk],[`\(`,..Chrs]).
  bracketCount(_,St1,`{`,Stk,Chrs) where (St2,.some(Ch)).=nextChr(St1) =>
    bracketCount(St1,St2,Ch,[`}`,..Stk],[`\{`,..Chrs]).
  bracketCount(_,St1,`[`,Stk,Chrs) where (St2,.some(Ch)).=nextChr(St1) =>
    bracketCount(St1,St2,Ch,[`]`,..Stk],[`\[`,..Chrs]).
  bracketCount(St,_,_,[],Chrs) => (St,.some(reverse(Chrs)::string)).
  bracketCount(St,St1,C,Stk,Chrs) where (St2,.some(Ch)) .= nextChr(St1) =>
    bracketCount(St,St2,Ch,Stk,[C,..Chrs]).
  bracketCount(St,St1,_,Bkts,Chrs) where atEof(St1) => valof{
    reportError("missing closing brackets: $(Bkts)",.some(makeLoc(St,St1)));
    valis (St1,.some(reverse(Chrs)::string))
  }

  readFormat(St) where (St1,.some(`:`)) .= nextChr(St) => readUntil(St1,`;`,[]).
  readFormat(St) => (St,.some("")).

  readUntil:(tokenState,char,cons[char]) => (tokenState,option[string]).
  readUntil(St,Qt,Chrs) where (Nx,.some(Qt)) .= nextChr(St) => (Nx,.some(reverse(Chrs)::string)).
  readUntil(St,Qt,Chrs) where (Nx,.some(Ch)) .= charRef(St) =>
    ((Ch==`\"` || Ch==`\n`) ?? valof{
	reportError("invalid char in format: $(Ch)",.some(makeLoc(Nx,Nx)));
	valis (St,.some(""))
      } || readUntil(Nx,Qt,[Ch,..Chrs])).
  readUntil(St,_,_) => (St,.some("")).

  stringBlob:(tokenState,tokenState,cons[char]) => (tokenState,option[token]).
  stringBlob(St,St0,Sf) where St1 ?= lookingAt(St,[`\"`,`\"`,`\"`]) &&
    Lc .= makeLoc(St0,St1) =>
    (St1,.some(.tok(Lc,.strTok([.segment(Lc,reverse(Sf)::string)])))).
  stringBlob(St,St0,Sf) where (St1,.some(Nx)) .= nextChr(St) =>
    stringBlob(St1,St0,[Nx,..Sf]).

  charRef(St) where Nx ?= lookingAt(St,[`\\`]) && (Nxt,.some(Ch)) .= nextChr(Nx) => backslashRef(Nxt,Ch).
  charRef(St) => nextChr(St).

  backslashRef:(tokenState,char) => (tokenState,option[char]).
  backslashRef(St,`a`) => (St,.some(`\a`)).
  backslashRef(St,`b`) => (St,.some(`\b`)).
  backslashRef(St,`e`) => (St,.some(`\e`)).
  backslashRef(St,`t`) => (St,.some(`\t`)).
  backslashRef(St,`n`) => (St,.some(`\n`)).
  backslashRef(St,`r`) => (St,.some(`\r`)).
  backslashRef(St,`u`) where (St1,.some(Hx)) .= hexChars(St,0) &&
      Stx ?= lookingAt(St1,[`;`]) => (Stx,.some(Hx::char)).
  backslashRef(St,Ch) => (St,.some(Ch)).

  hexChars:(tokenState,integer) => (tokenState,option[integer]).

  hexChars(St,Hx) where Hd?=hedChar(St) && Dg?=isHexDigit(Hd) =>
    hexChars(nxtSt(St),Hx*16+Dg).
  hexChars(St,Hx) => (St,.some(Hx)).

  readNumber:(tokenState) => (tokenState,option[token]).
  readNumber(St) where (Nx,.some(Mn)) .= readNatural(St,[]) => readMore(Nx,St,asInt(Mn)).

  readNatural:(tokenState,cons[char]) => (tokenState,option[string]).
  readNatural(St,Sf) where (Nx,.some(Dg)).=nextChr(St) && isDigit(Dg) =>
    readNatural(Nx,[Dg,..Sf]).
  readNatural(St,Sf) => (St,.some(reverse(Sf)::string)).

  readInt:(tokenState) => (tokenState,option[integer]).
  readInt(St) where Nx?=lookingAt(St,[`-`]) &&
      (St1,.some(Nt)).=readNatural(Nx,[]) => (St1,.some(-asInt(Nt))).
  readInt(St) where (NxSt,.some(N)) .= readNatural(St,[]) =>
    (NxSt,.some(asInt(N))).

  readMore:(tokenState,tokenState,integer) => (tokenState,option[token]).
  readMore(St,St0,Sf) where St1?=lookingAt(St,[`.`]) && Hd?=hedChar(St1) && isDigit(Hd) =>
    readFraction(St1,St0,asFlt(Sf),0.1).
  readMore(St,St0,Sf) => (St,.some(.tok(makeLoc(St0,St),.intTok(Sf)))).

  readFraction:(tokenState,tokenState,float,float) => (tokenState,option[token]).
  readFraction(St,St0,Sf,Scle) where (St1,.some(Hd)).=nextChr(St) && isDigit(Hd) =>
    readFraction(St1,St0,Sf+asFlt(digitVal(Hd))*Scle,Scle*0.1).
  readFraction(St,St0,Sf,_) where St1?=lookingAt(St,[`e`]) => readExponent(St1,St0,Sf).
  readFraction(St,St0,Sf,_) => (St,.some(.tok(makeLoc(St0,St),.fltTok(Sf)))).

  readExponent:(tokenState,tokenState,float) => (tokenState,option[token]).
  readExponent(St,St0,Mn) where (St1,.some(Ix)).=readInt(St) =>
    (St1,.some(.tok(makeLoc(St0,St1),.fltTok(Mn*(10.0**asFlt(Ix)))))).
  readExponent(St,St0,Mn) => (St,.some(.tok(makeLoc(St0,St),.fltTok(Mn)))).

  asInt:(string)=>integer.
  asInt(Txt) => (try Txt::integer catch { (_:exception) => unreachable}).

  asFlt:(integer)=>float.
  asFlt(X) => (try X::float catch { (_:exception) => unreachable}).

  asBig:(string)=>bigint.
  asBig(X) => (try X::bigint catch { (_:exception) => unreachable}).
}
