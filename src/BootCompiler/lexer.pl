:- module(lexer,
	  [nextToken/3,allTokens/3,
	   locOfToken/2,isToken/1,showToken/2,subTokenize/3]).
:- use_module(operators).
:- use_module(errors).
:- use_module(location).
:- use_module(misc).

/* tokenState(text,currLine,currOff,currPos,PkNm) */

hedChar(tokenState([Ch|_],_,_,_,_),Ch).

hedHedChar(tokenState([_,Ch|_],_,_,_,_),Ch).

hedHedHedChar(tokenState([_,_,Ch|_],_,_,_,_),Ch).

initSt(Pkg,Txt,tokenState(Txt,1,1,1,Pkg)).
initSt(Pkg,Chars,LineNo,Column,Base,tokenState(Chars,LineNo,Column,Base,Pkg)).

isTerminal(tokenState([],_,_,_,_)).

nxtSt(tokenState(['\n'|T],L,_,CP,Pk),tokenState(T,LN,1,CP1,Pk)) :- succ(L,LN), succ(CP,CP1).
nxtSt(tokenState([Ch|T],L,O,P,Pk),tokenState(T,L,O1,P1,Pk)) :- Ch\='\n',succ(O,O1),succ(P,P1).
nxtSt(tokenState([],L,O,P,Pk),tokenState([],L,O,P,Pk)).

nextSt(tokenState(['\n'|T],L,_,CP,Pk),tokenState(T,LN,1,CP1,Pk),'\n') :- succ(L,LN), succ(CP,CP1).
nextSt(tokenState([Ch|T],L,O,P,Pk),tokenState(T,L,O1,P1,Pk),Ch) :- Ch\='\n',succ(O,O1),succ(P,P1).

nxtNxtSt(St,St2) :- nxtSt(St,St1), nxtSt(St1,St2).

preSt(tokenState(T,L,O,P,Pk),Ch,tokenState([Ch|T],L,O1,P1,Pk),Ch) :- succ(O1,O),succ(P1,P).

lookingAt(St,Nxt,Test,Lc) :- lookingAt(St,Nxt,Test), makeLoc(St,Nxt,Lc).

lookingAt(St,St,[]).
lookingAt(St,NxSt,[Ch|M]) :- nextSt(St,St1,Ch), lookingAt(St1,NxSt,M).

makeLoc(tokenState(_,Ln,O,Ps,Pk),tokenState(_,_,_,Pe,_), loc(Pk,Ln,O,Ps,P)) :- P is Pe-Ps.

isToken(T) :- locOfToken(T,_).

locOfToken(lbrce(Lc),Lc).
locOfToken(rbrce(Lc),Lc).
locOfToken(lftTok(_,Lc),Lc).
locOfToken(rgtTok(_,Lc),Lc).
locOfToken(idTok(_,Lc),Lc).
locOfToken(idQTok(_,Lc),Lc).
locOfToken(bigintTok(_,Lc),Lc).
locOfToken(integerTok(_,Lc),Lc).
locOfToken(floatTok(_,Lc),Lc).
locOfToken(charTok(_,Lc),Lc).
locOfToken(stringTok(_,Lc),Lc).
locOfToken(termTok(Lc),Lc).
locOfToken(terminal,missing).

showToken(lftTok(Bkt,_),Chrs) :-
  bracket(Bkt,Lft,_,_,_),!,
  string_chars(Lft,Chrs).
showToken(rgtTok(Bkt,_),Chrs) :-
  bracket(Bkt,_,Rgt,_,_),!,
  string_chars(Rgt,Chrs).
showToken(idQTok(Id,_),St) :-
  string_chars(Id,St).
showToken(idTok(Id,_),St) :-
  string_chars(Id,St).
showToken(integerTok(Ix,_),Str) :-
  number_string(Ix,St),
  string_chars(St,Str).
showToken(bigintTok(Ix,_),Str) :-
  string_chars(Ix,Str).
showToken(floatTok(Dx,_),Str) :-
  number_string(Dx,St),
  string_chars(St,Str).
showToken(charTok(Cp,_),Str) :-
  appStr("`",Chrs,C0),
  appChr(Cp,C0,C1),
  appStr("`",C1,[]),
  string_chars(Chrs,Str).
showToken(stringTok(St,_),Str) :-
  appStr("\"",Chrs,C0),
  dispString(St,C0,C1),
  appStr("\"",C1,[]),
  string_chars(Chrs,Str).
showToken(termTok(_),['.',' ']).
showToken(terminal,[]).

dispString([],Cx,Cx).
dispString([segment(Txt,_)|Ts],C,Cx) :-
  appStr(Txt,C,C0),
  dispString(Ts,C0,Cx).
dispString([interpolate(Text,"",_)|Ts],C,Cx) :-
  appStr("$",C,C0),
  appStr(Text,C0,C1),
  dispString(Ts,C1,Cx).
dispString([coerce(Text,_)|Ts],C,Cx) :-
  appStr("#",C,C0),
  appStr(Text,C0,C1),
  dispString(Ts,C1,Cx).
dispString([interpolate(Text,Fmt,_)|Ts],C,Cx) :-
  appStr("$(",C,C0),
  appStr(Text,C0,C1),
  appStr("):",C1,C2),
  appStr(Fmt,C2,C3),
  appStr(";",C3,C4),
  dispString(Ts,C4,Cx).

isSpace(' ').
isSpace('\t').
isSpace('\n').

isDigit('0',0).
isDigit('1',1).
isDigit('2',2).
isDigit('3',3).
isDigit('4',4).
isDigit('5',5).
isDigit('6',6).
isDigit('7',7).
isDigit('8',8).
isDigit('9',9).

isHexDigit(Ch,D) :- isDigit(Ch,D).
isHexDigit('a',10).
isHexDigit('b',11).
isHexDigit('c',12).
isHexDigit('d',13).
isHexDigit('e',14).
isHexDigit('f',15).

skipToNx(St,NxSt) :- hedChar(St,Ch), isSpace(Ch), nxtSt(St,St1), skipToNx(St1,NxSt).
skipToNx(St,NxSt) :- hedChar(St,'-'), hedHedChar(St,'-'), hedHedHedChar(St,Ch), isSpace(Ch), lineComment(St,St2), skipToNx(St2,NxSt).
skipToNx(St,NxSt) :- hedChar(St,'/'), hedHedChar(St,'*'), nxtNxtSt(St,St1), blockComment(St1,St2), skipToNx(St2,NxSt).
skipToNx(St,St).

lineComment(St,NxSt) :- nextSt(St,NxSt,'\n').
lineComment(St,NxSt) :- nextSt(St,St1,_), lineComment(St1,NxSt).
lineComment(St,St).

blockComment(St,NxSt) :- hedChar(St,'*'), hedHedChar(St,'/'), nxtNxtSt(St,NxSt).
blockComment(St,NxSt) :- nxtSt(St,St1), blockComment(St1,NxSt).

nxTok(St,NxSt,integerTok(Code,Lc)) :-
  lookingAt(St,St1,['0','c'],_),
  charRef(St1,NxSt,Ch),
  char_code(Ch,Code),
  makeLoc(St,NxSt,Lc).
nxTok(St,NxSt,integerTok(Hx,Lc)) :-
  lookingAt(St,St1,['0','x'],_),
  readHex(St1,NxSt,0,Hx),
  makeLoc(St,NxSt,Lc).
nxTok(St,NxSt,bigintTok(Bg,Lc)) :-
  lookingAt(St,St1,['0','b'],_),
  readNat(St1,NxSt,Chrs),
  string_chars(Bg,Chrs),
  makeLoc(St,NxSt,Lc).
nxTok(St,NxSt,Tk) :-
  hedChar(St,Ch),
  isDigit(Ch,_),
  readNumber(St,NxSt,Tk).
nxTok(St,NxSt,idQTok(Id,Lc)) :-
  nextSt(St,St1,''''),
  readQuoted(St1,NxSt,'''',Id),
  makeLoc(St,NxSt,Lc).
nxTok(St,NxSt,charTok(Cp,Lc)) :-
  lookingAt(St,St1,['`'],_),
  charRef(St1,St2,Cp),
  nextSt(St2,NxSt,'`'),
  makeLoc(St,NxSt,Lc).
nxTok(St,NxSt,stringTok([segment(Seg,Lc)],Lc)) :-
  lookingAt(St,St1,['"','"','"']),
  stringBlob(St1,St2,Txt),
  lookingAt(St2,NxSt,['"','"','"']),
  string_chars(Seg,Txt),
  makeLoc(St1,St2,Lc).
nxTok(St,NxSt,Str) :-
  nextSt(St,St1,'"'),
  readString(St1,NxSt,Str).
nxTok(St,NxSt,idTok(Id,Lc)) :-
  hedChar(St,Ch),
  idStart(Ch),
  readIden(St,NxSt,Id),
  makeLoc(St,NxSt,Lc).
nxTok(St,NxSt,termTok(Lc)) :-
  lookingAt(St,NxSt,['.',' '],Lc).
nxTok(St,NxSt,termTok(Lc)) :-
  lookingAt(St,NxSt,['.','\t'],Lc).
nxTok(St,NxSt,termTok(Lc)) :-
  lookingAt(St,NxSt,['.','\n'],Lc).
nxTok(St,NxSt,Tok) :-
  nextSt(St,St1,Ch),
  follows('',Ch,_),
  followGraph(Ch,Id,St1,NxSt), !,
  makeLoc(St,NxSt,Lc),
  finalizeToken(Lc,Id,Tok).
nxTok(St,NxSt,Tk) :-
  nextSt(St,St1,Ch),
  makeLoc(St,St1,Lc),
  reportError("invalid character: %s",[[Ch]],Lc),
  skipToNx(St1,St2),
  nxTok(St2,NxSt,Tk).
nxTok(St,St,terminal) :- isTerminal(St).

readNumber(St,NxSt,Tk) :-
  readNumber(St,St,NxSt,Tk).

readNumber(St0,St,NxSt,Tk) :-
  readNat(St,St1,D),
  readMoreNumber(St0,St1,NxSt,D,Tk).

readNat(St,NxSt,[Ch|Dx]) :-
  nextSt(St,St1,Ch),
  isDigit(Ch,_),
  readNat(St1,NxSt,Dx).
readNat(St,St,[]).

chars_to_integer(['-'|Cs],N) :-
  chars_to_integer(0,Cs,P),
  N is -P.
chars_to_integer(Cs,N) :-
  chars_to_integer(0,Cs,N).
  
chars_to_integer(D,[],D).
chars_to_integer(D,[Ch|Cs],N) :-
  isDigit(Ch,Dx),
  D1 is D*10+Dx,
  chars_to_integer(D1,Cs,N).

readMoreNumber(St0,St,NxSt,DCs,floatTok(FP,Lc)) :-
  nextSt(St,St1,'.'),
  hedChar(St1,Dg),
  isDigit(Dg,_),
  readNat(St1,St2,FCs),
  readExponentChars(St2,NxSt,ECs),
  append(DCs,['.'|FCs],MCs),
  append(MCs,ECs,AllCs),
  catch(number_chars(FP,AllCs), error(syntax_error(float_overflow),_), FP is inf),
  makeLoc(St0,NxSt,Lc).
readMoreNumber(St0,St,St,DCs,integerTok(Ix,Lc)) :-
  chars_to_integer(DCs,Ix),
  makeLoc(St0,St,Lc).

readExponentChars(St,NxSt,['e'|SignAndDs]) :-
  (nextSt(St,St1,'e') ; nextSt(St,St1,'E')),
  readSignedExpChars(St1,NxSt,SignAndDs), !.
readExponentChars(St,St,[]).

readSignedExpChars(St,NxSt,['-'|Ds]) :-
  nextSt(St,St1,'-'),
  hedChar(St1,Dg),
  isDigit(Dg,_),
  readNat(St1,NxSt,Ds).
readSignedExpChars(St,NxSt,['+'|Ds]) :-
  nextSt(St,St1,'+'),
  hedChar(St1,Dg),
  isDigit(Dg,_),
  readNat(St1,NxSt,Ds).
readSignedExpChars(St,NxSt,Ds) :-
  hedChar(St,Dg),
  isDigit(Dg,_),
  readNat(St,NxSt,Ds).

readHex(St,NxSt,SF,Hx) :-
  nextSt(St,St1,D),
  isHexDigit(D,H), !,
  NF is SF*16+H,
  readHex(St1,NxSt,NF,Hx).
readHex(St,St,SF,SF).

charRef(St,Nxt,Chr) :-
  nextSt(St,St1,'\\'),
  nextSt(St1,St2,Ch),
  backslashRef(St2,Nxt,Ch,Chr).
charRef(St,Nxt,Chr) :-
    nextSt(St,Nxt,Chr).

backslashRef(St,St,'a','\a').
backslashRef(St,St,'b','\b').
backslashRef(St,St,'e','\e').
backslashRef(St,St,'t','\t').
backslashRef(St,St,'n','\n').
backslashRef(St,St,'r','\r').
backslashRef(St,Nxt,'u',Ch) :-
  hexChar(St,Nxt,0,Hx),
  string_codes(SS,[Hx]),
  string_chars(SS,[Ch]).
backslashRef(St,St,Ch,Ch).

hexChar(St,NxSt,SF,SF) :-
  nextSt(St,NxSt,';').
hexChar(St,NxSt,SF,Hx) :-
  nextSt(St,St1,D),
  isHexDigit(D,H),
  NF is SF*16+H,
  hexChar(St1,NxSt,NF,Hx).

readQuoted(St,NxSt,Stop,Id) :-
  readUntil(St,NxSt,Stop,Chrs),
  string_chars(Id,Chrs).

readUntil(St,NxSt,Stop,[]) :-
  nextSt(St,NxSt,Stop).
readUntil(St,NxSt,Stop,[Ch|Chrs]) :-
  charRef(St,St1,Ch),
  readUntil(St1,NxSt,Stop,Chrs).

stringBlob(St,St,[]) :- lookingAt(St,_,['"','"','"']).
stringBlob(St,NxSt,[Ch|L]) :-
  nextSt(St,St1,Ch),
  stringBlob(St1,NxSt,L).

readString(St,NxSt,stringTok(Str,Lc)) :-
  readMoreString(St,St2,Str),
  makeLoc(St,St2,Lc),
  nextSt(St2,NxSt,'"').

readMoreString(St,St,[]) :- hedChar(St,'"').
readMoreString(St,NxSt,[Seg|Segments]) :-
      nextSt(St,St1,'$'),
      hedChar(St1,'('),!,
      interpolation(St1,St2,Seg),
      readMoreString(St2,NxSt,Segments).
readMoreString(St,NxSt,[Seg|Segments]) :-
      nextSt(St,St1,'#'),
      hedChar(St1,'('),!,
      coercion(St1,St2,Seg),
      readMoreString(St2,NxSt,Segments).
readMoreString(St,NxSt,Segments) :-
      readStr(St,St1,Chars),!,
      string_chars(Seg,Chars),
      makeLoc(St,St1,Lc),
      appendSegment(Seg,Lc,Segments,More),
      readMoreString(St1,NxSt,More).

appendSegment("",_,Segments,Segments).
appendSegment(Seg,Lc,[segment(Seg,Lc)|More],More) :-
  \+Seg="".

readStr(St,St,[]) :- hedChar(St,'"'). /* Terminated by end of string */
readStr(St,St,[]) :- hedChar(St,'$'), hedHedChar(St,'('). /* interpolation */
readStr(St,St,[]) :- hedChar(St,'#'), hedHedChar(St,'(').
readStr(St,St1,[]) :- nextSt(St,St1,'\n'), !,
  makeLoc(St,St1,Lc),
  reportError("new line found in string",[],Lc).
readStr(St,NxSt,[Ch|Seg]) :- charRef(St,St1,Ch), readStr(St1,NxSt,Seg).

interpolation(St,NxSt,interpolate(Text,Fmt,Lc)) :-
  bracketCount(St,St1,Text),
  readFormat(St1,NxSt,FmtChars),
  string_chars(Fmt,FmtChars),
  makeLoc(St,NxSt,Lc).

coercion(St,NxSt,coerce(Text,Lc)) :-
  bracketCount(St,NxSt,Text),
  makeLoc(St,NxSt,Lc).
  
bracketCount(St,NxSt,Chrs) :-
  nextSt(St,St1,Ch), bracketCount(St,St1,NxSt,Ch,[],Chrs).

bracketCount(_,St,St,Cl,[Cl],[Cl]).
bracketCount(_,St1,NxSt,Cl,[Cl|Stk],[Cl|Chrs]) :-
  nextSt(St1,St2,Ch), bracketCount(St1,St2,NxSt,Ch,Stk,Chrs).
bracketCount(_,St1,NxSt,'(',Stk,['('|Chrs]) :-
  nextSt(St1,St2,Ch), bracketCount(St1,St2,NxSt,Ch,[')'|Stk],Chrs).
bracketCount(_,St1,NxSt,'[',Stk,['['|Chrs]) :-
  nextSt(St1,St2,Ch), bracketCount(St1,St2,NxSt,Ch,[']'|Stk],Chrs).
bracketCount(_,St1,NxSt,'{',Stk,['{'|Chrs]) :-
  nextSt(St1,St2,Ch), bracketCount(St1,St2,NxSt,Ch,['}'|Stk],Chrs).
bracketCount(St,_,St,_,[],[]). /* stop if the bracket stack is empty */
bracketCount(_,St1,NxSt,Ch,Stk,[Ch|Chrs]) :-
  nextSt(St1,St2,Chr), bracketCount(St1,St2,NxSt,Chr,Stk,Chrs).

readFormat(St,NxSt,Chrs) :- nextSt(St,St1,':'), readUntil(St1,NxSt,';',Chrs).
readFormat(St,St,[]) :- \+ hedChar(St,':').

idStart(L) :- char_type(L,alpha).
idStart('_').

idChar(X) :- idStart(X).
idChar(X) :- isDigit(X,_).

readIden(St,NxSt,Id) :- readId(St,NxSt,II), string_chars(Id,II).

readId(St,NxSt,[F|M]) :- nextSt(St,St1,F), idStart(F), readMoreId(St1,NxSt,M).

readMoreId(St,NxSt,[C|M]):- nextSt(St,St1,C), idChar(C), readMoreId(St1,NxSt,M).
readMoreId(St,St,[]).

followGraph(Ch,Id,St,NxSt) :- nextSt(St,St1,NxCh), follows(Ch,NxCh,NxId), followGraph(NxId,Id,St1,NxSt).
followGraph(Ch,Id,St,St) :- final(Ch,Id).

nextToken(St,NxSt,Tk) :- skipToNx(St,St1), nxTok(St1,NxSt,Tk),!.

allTokens(pkg(Pkg,_),Txt,Toks) :-
  initSt(Pkg,Txt,St),
  tokenize(St,_,Toks),!.

tokenize(St,NxSt,Toks) :-
  skipToNx(St,St1),
  nxTokenize(St1,NxSt,Toks).

nxTokenize(St,St,[]) :- isTerminal(St).
nxTokenize(St,NxSt,[Tok|More]) :- nxTok(St,St1,Tok), !,
%  dispToken(Tok),
  tokenize(St1,NxSt,More).

finalizeToken(Lc,Id,lftTok(Bkt,Lc)) :-
  bracket(Bkt,Id,_,_,_),!.
finalizeToken(Lc,Id,rgtTok(Bkt,Lc)) :-
  bracket(Bkt,_,Id,_,_),!.
finalizeToken(Lc,Id,idTok(Id,Lc)).

subTokenize(loc(Pkg,LineNo,Col,Off,_),Chars,Toks) :-
  tokenize(tokenState(Chars,LineNo,Col,Off,Pkg),_,Toks).

dispToken(Tk) :-
  showToken(Tk,Chrs),
  writef(Chrs),nl().
