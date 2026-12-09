star.compiler.syntax{
  -- Star concrete syntax parser using Star's grammar notation
  import star.

  import star.compiler.ast.
  import star.compiler.errors.
  import star.compiler.location.
  import star.compiler.operators.
  import star.compiler.token.
  import star.compiler.wff.

  needsTerm ::= .noNeed | .needOne.

  -- Public entry points

  public parseTokens:(cons[token]) => option[ast].
  parseTokens(Toks) where (Ast, _) ?= parsePkg(Toks) => .some(Ast).
  parseTokens(Toks) default => valof{
    if errorFree() then {
      Lc = ([Tk,.._] .= Toks ?? locOf(Tk) || .none);
      reportError("syntax error: unable to parse package", Lc)
    };
    valis .none
  }

  public parsePkg:() >> ast --> cons[token].
  parsePkg >> Pkg --> package >> Pkg, optDot, endOfTokens.

  public parseExpr:() >> ast --> cons[token].
  parseExpr >> E --> expression >> E, optDot, endOfTokens.

  -- Low-level token stream helpers (manual grammar-compatible equations)

  peekLoc:(cons[token]) => option[(option[locn], cons[token])].
  peekLoc([.tok(Lc, Tk),..Ts]) => .some((.some(Lc), [.tok(Lc, Tk),..Ts])).
  peekLoc([.endTok(Lc),..Ts]) => .some((.some(Lc), [.endTok(Lc),..Ts])).
  peekLoc([]) => .some((.none, [])).

  peekRgt:(cons[token], string) => option[((), cons[token])].
  peekRgt([.tok(Lc, .rgtTok(S)),..Ts], S) => .some(((), [.tok(Lc, .rgtTok(S)),..Ts])).
  peekRgt(_, _) default => .none.

  peekInfixDefOp:(cons[token]) => option[((), cons[token])].
  peekInfixDefOp([.tok(Lc, .idTok(Op)),..Ts]) where isExprInfixDefOp(Op) =>
    .some(((), [.tok(Lc, .idTok(Op)),..Ts])).
  peekInfixDefOp(_) default => .none.

  atEnd:(cons[token]) => option[((), cons[token])].
  atEnd([]) => .some(((), [])).
  atEnd([.endTok(Lc),..Ts]) => .some(((), [.endTok(Lc),..Ts])).
  atEnd(_) default => .none.

  endOfTokens:(cons[token]) => option[((), cons[token])].
  endOfTokens([]) => .some(((), [])).
  endOfTokens([.endTok(_)]) => .some(((), [])).
  endOfTokens([.endTok(_),..Ts]) => .some(((), Ts)).
  endOfTokens([Tk,..Ts]) => valof{
    reportError("unexpected trailing token $(Tk)", locOf(Tk));
    valis .some(((), Ts))
  }

  -- Depth-0 lookahead for grammar call arrow `-->` inside expressions or parens
  hasGrammarArrowAhead:(cons[token]) => option[((), cons[token])].
  hasGrammarArrowAhead(Toks) where scanForArrow(Toks, 0, .false) => .some(((), Toks)).
  hasGrammarArrowAhead(_) default => .none.

  hasGrammarArrowInParen:(cons[token]) => option[((), cons[token])].
  hasGrammarArrowInParen(Toks) where scanForArrow(Toks, 0, .true) => .some(((), Toks)).
  hasGrammarArrowInParen(_) default => .none.

  scanForArrow:(cons[token], integer, boolean) => boolean.
  scanForArrow([], _, _) => .false.
  scanForArrow([.endTok(_),.._], _, _) => .false.
  scanForArrow([.tok(_, .idTok("-->")),.._], 0, _) => .true.
  scanForArrow([.tok(_, .lftTok(_)),..Ts], D, InP) => scanForArrow(Ts, D+1, InP).
  scanForArrow([.tok(_, .rgtTok(_)),.._], 0, _) => .false.
  scanForArrow([.tok(_, .rgtTok("}")),..Ts], 1, .false) =>
    canContinueGrammarAfterBrace(Ts) && scanForArrow(Ts, 0, .false).
  scanForArrow([.tok(_, .rgtTok(".}")),..Ts], 1, .false) => .false.
  scanForArrow([.tok(_, .rgtTok(_)),..Ts], D, InP) => scanForArrow(Ts, D-1, InP).
  scanForArrow([.tok(_, .idTok(S)),.._], 0, InP) where isArrowStop(S, InP) => .false.
  scanForArrow([_,..Ts], D, InP) => scanForArrow(Ts, D, InP).

  canContinueGrammarAfterBrace:(cons[token]) => boolean.
  canContinueGrammarAfterBrace([.tok(_, .idTok(S)),.._]) =>
    S=="," || S=="|" || S=="*" || S=="+" || S==">>" || S=="-->".
  canContinueGrammarAfterBrace(_) default => .false.

  isArrowStop:(string, boolean) => boolean.
  isArrowStop(S, InP) => case S in {
    | ". " => .true
    | ";" => .true
    | "::=" => .true
    | "~>" => .true
    | "<~" => .true
    | "=" => .true
    | ":=" => .true
    | "=>" => ~InP
    | "then" => ~InP
    | "else" => ~InP
    | "do" => ~InP
    | "in" => ~InP
    | "catch" => ~InP
    | _ default => .false
  }

  -- Depth-0 lookahead for constraint arrow `|=` in types/definitions
  hasConstraintBar:(cons[token]) => option[((), cons[token])].
  hasConstraintBar(Toks) where scanForBarEq(Toks, 0) => .some(((), Toks)).
  hasConstraintBar(_) default => .none.

  scanForBarEq:(cons[token], integer) => boolean.
  scanForBarEq([], _) => .false.
  scanForBarEq([.endTok(_),.._], _) => .false.
  scanForBarEq([.tok(_, .idTok("|=")),.._], 0) => .true.
  scanForBarEq([.tok(_, .lftTok(_)),..Ts], D) => scanForBarEq(Ts, D+1).
  scanForBarEq([.tok(_, .rgtTok(_)),.._], 0) => .false.
  scanForBarEq([.tok(_, .rgtTok("}")),..Ts], 1) =>
    canContinueConstraintAfterBrace(Ts) && scanForBarEq(Ts, 0).
  scanForBarEq([.tok(_, .rgtTok(".}")),.._], 1) => .false.
  scanForBarEq([.tok(_, .rgtTok(_)),..Ts], D) => scanForBarEq(Ts, D-1).
  scanForBarEq([.tok(_, .idTok(S)),.._], 0) where isConstraintStop(S) => .false.
  scanForBarEq([_,..Ts], D) => scanForBarEq(Ts, D).

  canContinueConstraintAfterBrace:(cons[token]) => boolean.
  canContinueConstraintAfterBrace([.tok(_, .idTok(S)),.._]) => S=="|=" || S==",".
  canContinueConstraintAfterBrace(_) default => .false.

  isConstraintStop:(string) => boolean.
  isConstraintStop(S) => case S in {
    | ". " => .true
    | ";" => .true
    | ":" => .true
    | "::=" => .true
    | "~>" => .true
    | "-->" => .true
    | ">>" => .true
    | "=" => .true
    | ":=" => .true
    | "|" => .true
    | "do" => .true
    | "where" => .true
    | _ default => .false
  }

  -- Depth-0 lookahead for `<~` in type constraints
  hasLtTildeAhead:(cons[token]) => option[((), cons[token])].
  hasLtTildeAhead(Toks) where scanForLtTilde(Toks, 0) => .some(((), Toks)).
  hasLtTildeAhead(_) default => .none.

  scanForLtTilde:(cons[token], integer) => boolean.
  scanForLtTilde([], _) => .false.
  scanForLtTilde([.endTok(_),.._], _) => .false.
  scanForLtTilde([.tok(_, .idTok("<~")),.._], 0) => .true.
  scanForLtTilde([.tok(_, .lftTok(_)),..Ts], D) => scanForLtTilde(Ts, D+1).
  scanForLtTilde([.tok(_, .rgtTok(_)),.._], 0) => .false.
  scanForLtTilde([.tok(_, .rgtTok(_)),..Ts], D) => scanForLtTilde(Ts, D-1).
  scanForLtTilde([.tok(_, .idTok(S)),.._], 0) where
      (S=="," || S=="|=" || S==". " || S==";" || S=="=>" || S=="::=" || S=="~>" || S=="-->") => .false.
  scanForLtTilde([_,..Ts], D) => scanForLtTilde(Ts, D).

  -- Depth-0 lookahead for `<-` in monad actions
  hasMonadLiftAhead:(cons[token]) => option[((), cons[token])].
  hasMonadLiftAhead(Toks) where scanForMonadLift(Toks, 0) => .some(((), Toks)).
  hasMonadLiftAhead(_) default => .none.

  scanForMonadLift:(cons[token], integer) => boolean.
  scanForMonadLift([], _) => .false.
  scanForMonadLift([.endTok(_),.._], _) => .false.
  scanForMonadLift([.tok(_, .idTok("<-")),.._], 0) => .true.
  scanForMonadLift([.tok(_, .lftTok(_)),..Ts], D) => scanForMonadLift(Ts, D+1).
  scanForMonadLift([.tok(_, .rgtTok(_)),.._], 0) => .false.
  scanForMonadLift([.tok(_, .rgtTok(_)),..Ts], D) => scanForMonadLift(Ts, D-1).
  scanForMonadLift([.tok(_, .idTok(S)),.._], 0) where isMonadLiftStop(S) => .false.
  scanForMonadLift([_,..Ts], D) => scanForMonadLift(Ts, D).

  isMonadLiftStop:(string) => boolean.
  isMonadLiftStop(S) => case S in {
    | ";" => .true
    | ". " => .true
    | "then" => .true
    | "else" => .true
    | "do" => .true
    | "in" => .true
    | "catch" => .true
    | "=>" => .true
    | "::=" => .true
    | "~>" => .true
    | "<~" => .true
    | "-->" => .true
    | "|" => .true
    | "=" => .true
    | ":=" => .true
    | _ default => .false
  }

  -- Depth-0 lookahead for `.=` / `?=` match conditions/actions
  hasMatchOpAhead:(cons[token]) => option[((), cons[token])].
  hasMatchOpAhead([.tok(_, .idTok("~")),.._]) => .none.
  hasMatchOpAhead(Toks) where scanForMatchOp(Toks, 0) => .some(((), Toks)).
  hasMatchOpAhead(_) default => .none.

  scanForMatchOp:(cons[token], integer) => boolean.
  scanForMatchOp([], _) => .false.
  scanForMatchOp([.endTok(_),.._], _) => .false.
  scanForMatchOp([.tok(_, .idTok(".=")),.._], 0) => .true.
  scanForMatchOp([.tok(_, .idTok("?=")),.._], 0) => .true.
  scanForMatchOp([.tok(_, .lftTok(_)),..Ts], D) => scanForMatchOp(Ts, D+1).
  scanForMatchOp([.tok(_, .rgtTok(_)),.._], 0) => .false.
  scanForMatchOp([.tok(_, .rgtTok(_)),..Ts], D) => scanForMatchOp(Ts, D-1).
  scanForMatchOp([.tok(_, .idTok(S)),.._], 0) where isMatchStop(S) => .false.
  scanForMatchOp([_,..Ts], D) => scanForMatchOp(Ts, D).

  isMatchStop:(string) => boolean.
  isMatchStop(S) => case S in {
    | "&&" => .true
    | "||" => .true
    | "??" => .true
    | "*>" => .true
    | "in" => .true
    | "=>" => .true
    | "do" => .true
    | "then" => .true
    | "else" => .true
    | "catch" => .true
    | "=" => .true
    | ":=" => .true
    | ";" => .true
    | ". " => .true
    | "," => .true
    | "|" => .true
    | "::=" => .true
    | "~>" => .true
    | "<~" => .true
    | "-->" => .true
    | "==" => .true
    | "~=" => .true
    | "<" => .true
    | "=<" => .true
    | ">" => .true
    | ">=" => .true
    | "where" => .true
    | _ default => .false
  }

  -- Lookahead for theta-only starters inside `{ ... }` in expression position
  looksLikeThetaStart:(cons[token]) => option[((), cons[token])].
  looksLikeThetaStart(Toks) where isThetaStart(Toks) => .some(((), Toks)).
  looksLikeThetaStart(_) default => .none.

  isThetaStart:(cons[token]) => boolean.
  isThetaStart([.tok(_, .idTok(K)),.._]) where isThetaKw(K) => .true.
  isThetaStart([.tok(_, .idTok(_)), .tok(_, .idTok(":")),..Ts]) => ~hasBarBeforeTerm(Ts, 0).
  isThetaStart([.tok(_, .idQTok(_)), .tok(_, .idTok(":")),..Ts]) => ~hasBarBeforeTerm(Ts, 0).
  isThetaStart([.tok(_, .idTok(_)), .tok(_, .idTok(Op)),.._]) where isThetaDefOp(Op) => .true.
  isThetaStart([.tok(_, .idQTok(_)), .tok(_, .idTok(Op)),.._]) where isThetaDefOp(Op) => .true.
  isThetaStart([.tok(_, .lftTok("[|")),..Ts]) where hasRuleAfterBracket(Ts, 1) => .true.
  isThetaStart([.tok(_, .idTok(Id)), .tok(_, .lftTok("(")),..Ts]) where ~isOperator(Id) && ~keyword(Id) && hasRuleAfterBracket(Ts, 1) => .true.
  isThetaStart([.tok(_, .idQTok(_)), .tok(_, .lftTok("(")),..Ts]) where hasRuleAfterBracket(Ts, 1) => .true.
  isThetaStart(_) default => .false.

  hasBarBeforeTerm:(cons[token], integer) => boolean.
  hasBarBeforeTerm([], _) => .false.
  hasBarBeforeTerm([.endTok(_),.._], _) => .false.
  hasBarBeforeTerm([.tok(_, .idTok("|")),.._], 0) => .true.
  hasBarBeforeTerm([.tok(_, .idTok(". ")),.._], 0) => .false.
  hasBarBeforeTerm([.tok(_, .idTok("::=")),.._], 0) => .false.
  hasBarBeforeTerm([.tok(_, .lftTok(_)),..Ts], D) => hasBarBeforeTerm(Ts, D+1).
  hasBarBeforeTerm([.tok(_, .rgtTok(_)),.._], 0) => .false.
  hasBarBeforeTerm([.tok(_, .rgtTok(_)),..Ts], D) => hasBarBeforeTerm(Ts, D-1).
  hasBarBeforeTerm([_,..Ts], D) => hasBarBeforeTerm(Ts, D).

  isThetaKw:(string) => boolean.
  isThetaKw(K) => case K in {
    | "public" => .true
    | "private" => .true
    | "import" => .true
    | "contract" => .true
    | "implementation" => .true
    | "all" => .true
    | "exists" => .true
    | "@" => .true
    | _ default => .false
  }

  isThetaDefOp:(string) => boolean.
  isThetaDefOp(Op) => case Op in {
    | "=" => .true
    | ":=" => .true
    | "::=" => .true
    | "~>" => .true
    | "<~" => .true
    | "-->" => .true
    | "@" => .true
    | _ default => .false
  }

  hasRuleAfterBracket:(cons[token], integer) => boolean.
  hasRuleAfterBracket([], _) => .false.
  hasRuleAfterBracket([.tok(_, .lftTok(_)),..Ts], D) => hasRuleAfterBracket(Ts, D+1).
  hasRuleAfterBracket([.tok(_, .rgtTok(_)),..Ts], 1) => startsRuleTail(Ts).
  hasRuleAfterBracket([.tok(_, .rgtTok(_)),..Ts], D) => hasRuleAfterBracket(Ts, D-1).
  hasRuleAfterBracket([_,..Ts], D) => hasRuleAfterBracket(Ts, D).

  startsRuleTail:(cons[token]) => boolean.
  startsRuleTail([.tok(_, .idTok(S)),.._]) =>
    S=="=>" || S=="do" || S=="where" || S=="default" || S=="-->" || S==">>".
  startsRuleTail([.tok(_, .lftTok("{")),.._]) => .true.
  startsRuleTail(_) default => .false.

  -- Skip to token stream immediately following matching closing bracket
  skipToClose:(cons[token], integer) => option[cons[token]].
  skipToClose([], _) => .none.
  skipToClose([.endTok(_),.._], _) => .none.
  skipToClose([.tok(_, .lftTok(_)),..Ts], D) => skipToClose(Ts, D+1).
  skipToClose([.tok(_, .rgtTok(_)),..Ts], 1) => .some(Ts).
  skipToClose([.tok(_, .rgtTok(_)),..Ts], D) => skipToClose(Ts, D-1).
  skipToClose([_,..Ts], D) => skipToClose(Ts, D).

  -- Lookahead after `(` to detect a lambda parameter list `(P1, ...) [where/default] => | do | {`
  hasLambdaAfterParen:(cons[token], integer) => option[((), cons[token])].
  hasLambdaAfterParen(Toks, MaxPr) where Rest ?= skipToClose(Toks, 1) && isLambdaTail(Rest, MaxPr) =>
    .some(((), Toks)).
  hasLambdaAfterParen(_, _) default => .none.

  isLambdaTail:(cons[token], integer) => boolean.
  isLambdaTail([.tok(_, .idTok("=>")),.._], MaxPr) => 950 =< MaxPr.
  isLambdaTail([.tok(_, .idTok("do")),.._], MaxPr) => 1200 =< MaxPr.
  isLambdaTail([.tok(_, .lftTok("{")),.._], _) => .true.
  isLambdaTail([.tok(_, .idTok("where")),..Ts], MaxPr) => scanLambdaAfterMod(Ts, 0, MaxPr).
  isLambdaTail([.tok(_, .idTok("default")),..Ts], MaxPr) => isLambdaTail(Ts, MaxPr).
  isLambdaTail(_, _) default => .false.

  scanLambdaAfterMod:(cons[token], integer, integer) => boolean.
  scanLambdaAfterMod([], _, _) => .false.
  scanLambdaAfterMod([.endTok(_),.._], _, _) => .false.
  scanLambdaAfterMod([.tok(_, .idTok("=>")),.._], 0, MaxPr) => 950 =< MaxPr.
  scanLambdaAfterMod([.tok(_, .idTok("do")),.._], 0, MaxPr) => 1200 =< MaxPr.
  scanLambdaAfterMod([.tok(_, .lftTok(_)),..Ts], D, MaxPr) => scanLambdaAfterMod(Ts, D+1, MaxPr).
  scanLambdaAfterMod([.tok(_, .rgtTok(_)),.._], 0, _) => .false.
  scanLambdaAfterMod([.tok(_, .rgtTok(_)),..Ts], D, MaxPr) => scanLambdaAfterMod(Ts, D-1, MaxPr).
  scanLambdaAfterMod([.tok(_, .idTok(S)),.._], 0, _) where (S==". " || S==";" || S=="|" || S==",") => .false.
  scanLambdaAfterMod([_,..Ts], D, MaxPr) => scanLambdaAfterMod(Ts, D, MaxPr).

  -- Lookahead in `caseActionArm` for `ident { body }` where `{ body }` ends the arm
  peekArmBrace:(cons[token]) => option[((), cons[token])].
  peekArmBrace([.tok(Lc, .lftTok("{")),..Ts]) where
      Rest ?= skipToClose(Ts, 1) && isArmEnd(Rest) =>
    .some(((), [.tok(Lc, .lftTok("{")),..Ts])).
  peekArmBrace(_) default => .none.

  isArmEnd:(cons[token]) => boolean.
  isArmEnd([]) => .true.
  isArmEnd([.endTok(_),.._]) => .true.
  isArmEnd([.tok(_, .idTok("|")),.._]) => .true.
  isArmEnd([.tok(_, .idTok(". ")),.._]) => .true.
  isArmEnd([.tok(_, .rgtTok("}")),.._]) => .true.
  isArmEnd(_) default => .false.

  -- Lookahead in `singleAction` for `lbl { body }` not continuing as a record expr/pattern
  peekLabeledBlock:(cons[token]) => option[((), cons[token])].
  peekLabeledBlock([.tok(Lc, .lftTok("{")),..Ts]) where
      Rest ?= skipToClose(Ts, 1) && ~continuesAfterRec(Rest) =>
    .some(((), [.tok(Lc, .lftTok("{")),..Ts])).
  peekLabeledBlock(_) default => .none.

  continuesAfterRec:(cons[token]) => boolean.
  continuesAfterRec([.tok(_, .idTok(S)),.._]) =>
    S=="." || S=="=" || S==":=" || S==".=" || S=="?=" || S=="!" || S=="!!" || S=="::" || S==":" ||
    _ ?= isExprInfixOp(S) || _ ?= isExprPostfixOp(S).
  continuesAfterRec([.tok(_, .lftTok("(")),.._]) => .true.
  continuesAfterRec([.tok(_, .lftTok("[")),.._]) => .true.
  continuesAfterRec(_) default => .false.

  -- Check whether next token can legally start the RHS of an expression infix op
  legalExprStart:(cons[token], integer) => option[((), cons[token])].
  legalExprStart([.tok(Lc, Tk),..Ts], Pr) where legalRightTk(Tk, Pr) =>
    .some(((), [.tok(Lc, Tk),..Ts])).
  legalExprStart(_, _) default => .none.

  legalRightTk:(tk, integer) => boolean.
  legalRightTk(.idTok(". "), _) => .false.
  legalRightTk(.idTok(Op), Pr) where (PPr, _) ?= isExprPrefixOp(Op) => PPr =< Pr.
  legalRightTk(.idTok("let"), Pr) => 900 =< Pr.
  legalRightTk(.idTok("case"), Pr) => 901 =< Pr.
  legalRightTk(.idTok("try"), Pr) => 1200 =< Pr.
  legalRightTk(.idTok("valof"), Pr) => 300 =< Pr.
  legalRightTk(.idTok("collect"), Pr) => 300 =< Pr.
  legalRightTk(.idTok("do"), Pr) => 200 =< Pr.
  legalRightTk(.idTok("generator"), _) => .true.
  legalRightTk(.idTok("task"), _) => .true.
  legalRightTk(.idTok("fiber"), _) => .true.
  legalRightTk(.idTok("unreachable"), _) => .true.
  legalRightTk(.idTok("ζ"), _) => .true.
  legalRightTk(.idTok("zeta"), _) => .true.
  legalRightTk(.idTok("."), _) => .true.
  legalRightTk(.idTok(Op), _) => ~isOperator(Op) && ~keyword(Op).
  legalRightTk(.idQTok(_), _) => .true.
  legalRightTk(.intTok(_), _) => .true.
  legalRightTk(.bigTok(_), _) => .true.
  legalRightTk(.fltTok(_), _) => .true.
  legalRightTk(.chrTok(_), _) => .true.
  legalRightTk(.strTok(_), _) => .true.
  legalRightTk(.lftTok(_), _) => .true.
  legalRightTk(_, _) default => .false.

  -- Only allow postfix `*`/`+` when it cannot continue as an infix operator (matches opg.star:56-60)
  canFollowPostfix:(cons[token], integer) => option[((), cons[token])].
  canFollowPostfix(Toks, PPr) where canFollowPostfixToks(Toks, PPr) => .some(((), Toks)).
  canFollowPostfix(_, _) default => .none.

  canFollowPostfixToks:(cons[token], integer) => boolean.
  canFollowPostfixToks([], _) => .true.
  canFollowPostfixToks([.endTok(_),.._], _) => .true.
  canFollowPostfixToks([.tok(_, Tk),.._], PPr) where ~legalRightTk(Tk, PPr) => .true.
  canFollowPostfixToks(_, _) default => .false.

  -- Error helper usable in grammar guards
  err:(string, option[locn]) => boolean.
  err(Msg, Lc) => valof{
    reportError(Msg, Lc);
    valis .true
  }

  -- Skip tokens until a safe recovery point (dotSpace, closing delimiter, or EOF)
  skipBadDef:(cons[token], string) => option[((), cons[token])].
  skipBadDef([], _) => .some(((), [])).
  skipBadDef([.endTok(Lc),..Ts], _) => .some(((), [.endTok(Lc),..Ts])).
  skipBadDef([.tok(Lc, .rgtTok(Close)),..Ts], Close) => .some(((), [.tok(Lc, .rgtTok(Close)),..Ts])).
  skipBadDef([.tok(Lc, Tk),..Ts], Close) => valof{
    reportError("unexpected token $(Tk) in definition", .some(Lc));
    valis .some(((), syncDef(Ts, Close)))
  }

  syncDef:(cons[token], string) => cons[token].
  syncDef([], _) => [].
  syncDef([.endTok(Lc),..Ts], _) => [.endTok(Lc),..Ts].
  syncDef([.tok(Lc, .rgtTok(Close)),..Ts], Close) => [.tok(Lc, .rgtTok(Close)),..Ts].
  syncDef([.tok(_, .idTok(". ")),..Ts], _) => Ts.
  syncDef([_,..Ts], Close) => syncDef(Ts, Close).

  -- Basic token matchers

  kw:(string) >> locn --> cons[token].
  kw(S) >> Lc --> [.tok(Lc, .idTok(S))].

  lft:(string) >> locn --> cons[token].
  lft(S) >> Lc --> [.tok(Lc, .lftTok(S))].

  rgt:(string) >> locn --> cons[token].
  rgt(S) >> Lc --> [.tok(Lc, .rgtTok(S))].

  lp:() >> locn --> cons[token].
  lp >> Lc --> lft("(") >> Lc.
  rp:() >> locn --> cons[token].
  rp >> Lc --> rgt(")") >> Lc.
  lb:() >> locn --> cons[token].
  lb >> Lc --> lft("[") >> Lc.
  rb:() >> locn --> cons[token].
  rb >> Lc --> rgt("]") >> Lc.
  lbr:() >> locn --> cons[token].
  lbr >> Lc --> lft("{") >> Lc.
  rbr:() >> locn --> cons[token].
  rbr >> Lc --> rgt("}") >> Lc.
  lqbr:() >> locn --> cons[token].
  lqbr >> Lc --> lft("{.") >> Lc.
  lmb:() >> locn --> cons[token].
  lmb >> Lc --> lft("[|") >> Lc.
  ltest:() >> locn --> cons[token].
  ltest >> Lc --> lft("{?") >> Lc.
  liota:() >> locn --> cons[token].
  liota >> Lc --> lft("{!") >> Lc.

  comma:() >> locn --> cons[token].
  comma >> Lc --> kw(",") >> Lc.
  semi:() >> locn --> cons[token].
  semi >> Lc --> kw(";") >> Lc.
  bar:() >> locn --> cons[token].
  bar >> Lc --> kw("|") >> Lc.
  dot:() >> locn --> cons[token].
  dot >> Lc --> kw(".") >> Lc.
  dotSpace:() >> locn --> cons[token].
  dotSpace >> Lc --> kw(". ") >> Lc.

  optDot:() >> () --> cons[token].
  optDot >> () --> dotSpace.
  optDot default >> () --> [].

  optBar:() >> () --> cons[token].
  optBar >> () --> bar.
  optBar default >> () --> [].

  expectId:(string, string) >> option[locn] --> cons[token].
  expectId(S, _) >> .some(Lc) --> [.tok(Lc, .idTok(S))].
  expectId(S, Ctx) default >> Lc -->
    peekLoc >> Lc, { err("expected '#(S)' in #(Ctx)", Lc) }.

  expectRgt:(string, string) >> option[locn] --> cons[token].
  expectRgt(S, _) >> .some(Lc) --> [.tok(Lc, .rgtTok(S))].
  expectRgt(S, Ctx) default >> Lc -->
    peekLoc >> Lc, { err("missing '#(S)' in #(Ctx)", Lc) }.

  -- Terminator protocol (matches opg.star needsTerm rules)

  astNeedsTerm:(ast) => needsTerm.
  astNeedsTerm(.tpl(_, "{}", _)) => .noNeed.
  astNeedsTerm(.tpl(_, "{..}", _)) => .noNeed.
  astNeedsTerm(.app(_, _, .tpl(_, "{}", _))) => .noNeed.
  astNeedsTerm(.app(_, _, .tpl(_, "{..}", _))) => .noNeed.
  astNeedsTerm(.app(_, .nme(_, Op), .tpl(_, "()", [_, R]))) where _ ?= isInfixOp(Op) => astNeedsTerm(R).
  astNeedsTerm(.app(_, .nme(_, Op), .tpl(_, "()", [R]))) where _ ?= isPrefixOp(Op) => astNeedsTerm(R).
  astNeedsTerm(_) default => .needOne.

  checkTerm:(needsTerm, string) >> () --> cons[token].
  checkTerm(_, _) >> () --> dotSpace.
  checkTerm(_, Close) >> () --> peekRgt(Close).
  checkTerm(_, _) >> () --> atEnd.
  checkTerm(.noNeed, _) >> () --> [].
  checkTerm(.needOne, _) default >> () -->
    peekLoc >> Lc, { err("missing terminator", Lc) }.

  -- Identifiers, literals & string interpolation

  ident:() >> ast --> cons[token].
  ident >> .nme(.some(Lc), Nm) --> [.tok(Lc, .idTok(Nm))], { ~isOperator(Nm) && ~keyword(Nm) }.
  ident >> .qnm(.some(Lc), Nm) --> [.tok(Lc, .idQTok(Nm))].

  fieldIdent:() >> ast --> cons[token].
  fieldIdent >> .nme(.some(Lc), Fld) --> [.tok(Lc, .idTok(Fld))], { ~final(Fld) }.
  fieldIdent >> .qnm(.some(Lc), Fld) --> [.tok(Lc, .idQTok(Fld))].

  parenOp:() >> ast --> cons[token].
  parenOp >> .tpl(mergeLoc(.some(L1), .some(L2)), "()", [.nme(.some(OLc), Op)]) -->
    lp >> L1, [.tok(OLc, .idTok(Op))], { isOperator(Op) || ~keyword(Op) }, rp >> L2.
  parenOp >> .tpl(mergeLoc(.some(L1), .some(L2)), "()", [.qnm(.some(OLc), Op)]) -->
    lp >> L1, [.tok(OLc, .idQTok(Op))], rp >> L2.

  defName:() >> ast --> cons[token].
  defName >> N --> ident >> N.
  defName >> N --> parenOp >> N.

  numericLit:() >> ast --> cons[token].
  numericLit >> .int(.some(Lc), Ix) --> [.tok(Lc, .intTok(Ix))].
  numericLit >> .big(.some(Lc), Bx) --> [.tok(Lc, .bigTok(Bx))].
  numericLit >> .num(.some(Lc), Fx) --> [.tok(Lc, .fltTok(Fx))].

  stringLiteral:() >> ast --> cons[token].
  stringLiteral >> interpolateString(Segs, .some(Lc)) --> [.tok(Lc, .strTok(Segs))].

  interpolateString:(cons[stringSegment], option[locn]) => ast.
  interpolateString([], Lc) => .str(Lc, "").
  interpolateString([Seg], _) => handleInterpolation(Seg).
  interpolateString(Els, Lc) where size(Els) > 1 =>
    unary(Lc, "_str_multicat", handleInterpolations(Els, Lc)).

  handleInterpolations:(cons[stringSegment], option[locn]) => ast.
  handleInterpolations(.nil, Lc) => enum(Lc, "nil").
  handleInterpolations(.cons(H, T), Lc) =>
    mkCon(Lc, "cons", [handleInterpolation(H), handleInterpolations(T, Lc)]).

  segLoc:(stringSegment) => option[locn].
  segLoc(.segment(Lc, _)) => .some(Lc).
  segLoc(.interpolate(Lc, _, _)) => .some(Lc).
  segLoc(.evaluate(Lc, _)) => .some(Lc).

  handleInterpolation:(stringSegment) => ast.
  handleInterpolation(.segment(Lc, Str)) => .str(.some(Lc), Str).
  handleInterpolation(.interpolate(Lc, Toks, "")) where (A, _) ?= parseExpr(Toks) =>
    unary(.some(Lc), "disp", A).
  handleInterpolation(.interpolate(Lc, Toks, Frmt)) where (A, _) ?= parseExpr(Toks) =>
    binary(.some(Lc), "_format", A, .str(.some(Lc), Frmt)).
  handleInterpolation(.evaluate(Lc, Toks)) where (A, _) ?= parseExpr(Toks) => A.
  handleInterpolation(Seg) default => valof{
    reportError("cannot parse interpolated segment $(Seg)", segLoc(Seg));
    valis .str(segLoc(Seg), "")
  }

  -- Package structure & theta environments

  package:() >> ast --> cons[token].
  package >> .app(mergeLoc(locOf(Nm), mergeLoc(.some(L1), L2)), Nm, .tpl(mergeLoc(.some(L1), L2), "{}", Defs)) -->
    packageName >> Nm,
    lbr >> L1,
    thetaBody("}") >> Defs,
    expectRgt("}", "package body") >> L2.

  packageName:() >> ast --> cons[token].
  packageName >> Full --> ident >> First, packageNameRest(First) >> Full.

  packageNameRest:(ast) >> ast --> cons[token].
  packageNameRest(Acc) >> Full -->
    dot, fieldIdent >> Seg,
    packageNameRest(binary(mergeLoc(locOf(Acc), locOf(Seg)), ".", Acc, Seg)) >> Full.
  packageNameRest(Acc) default >> Acc --> [].

  importPkgSpec:() >> ast --> cons[token].
  importPkgSpec >> Out --> packageName >> Nm, optImportVersion(Nm) >> Out.

  optImportVersion:(ast) >> ast --> cons[token].
  optImportVersion(Nm) >> binary(mergeLoc(locOf(Nm), locOf(V)), "#", Nm, V) -->
    kw("#"), versionSpec >> V.
  optImportVersion(Nm) default >> Nm --> [].

  versionSpec:() >> ast --> cons[token].
  versionSpec >> Full --> versionAtom >> First, versionRest(First) >> Full.

  versionAtom:() >> ast --> cons[token].
  versionAtom >> .nme(.some(Lc), Nm) --> [.tok(Lc, .idTok(Nm))], { ~isOperator(Nm) }.
  versionAtom >> .int(.some(Lc), Ix) --> [.tok(Lc, .intTok(Ix))].
  versionAtom >> .num(.some(Lc), Fx) --> [.tok(Lc, .fltTok(Fx))].

  versionRest:(ast) >> ast --> cons[token].
  versionRest(Acc) >> Full -->
    dot, versionAtom >> Seg,
    versionRest(binary(mergeLoc(locOf(Acc), locOf(Seg)), ".", Acc, Seg)) >> Full.
  versionRest(Acc) default >> Acc --> [].

  thetaBody:(string) >> cons[ast] --> cons[token].
  thetaBody(Close) >> [] --> peekRgt(Close).
  thetaBody(_) >> [] --> atEnd.
  thetaBody(Close) >> [D,..Ds] -->
    definition >> D,
    checkTerm(astNeedsTerm(D), Close),
    thetaBody(Close) >> Ds.
  thetaBody(Close) >> Ds -->
    ~peekRgt(Close), ~atEnd,
    skipBadDef(Close),
    thetaBody(Close) >> Ds.

  typeStmtBody:(string) >> cons[ast] --> cons[token].
  typeStmtBody(Close) >> [] --> peekRgt(Close).
  typeStmtBody(_) >> [] --> atEnd.
  typeStmtBody(Close) >> [D,..Ds] -->
    typeStmt >> D,
    checkTerm(astNeedsTerm(D), Close),
    typeStmtBody(Close) >> Ds.
  typeStmtBody(Close) >> Ds -->
    ~peekRgt(Close), ~atEnd,
    skipBadDef(Close),
    typeStmtBody(Close) >> Ds.

  typeStmt:() >> ast --> cons[token].
  typeStmt >> unary(mergeLoc(.some(L), locOf(E)), "@", E) --> kw("@") >> L, expression >> E.
  typeStmt >> D --> quantifiedTypeDef >> D.
  typeStmt >> wrapTypeDefConstrain(Cs, D) --> hasConstraintBar, typeConstraints >> Cs, kw("|="), typeDefAfterPrefix >> D.
  typeStmt >> D --> typeDefCore >> D.
  typeStmt >> D --> defName >> Nm, typeStmtNameTail(Nm) >> D.

  typeStmtNameTail:(ast) >> ast --> cons[token].
  typeStmtNameTail(Nm) >> mkTypeDeclaration(mergeLoc(locOf(Nm), locOf(T)), Nm, T) -->
    kw(":"), typeExpr >> T.
  typeStmtNameTail(Nm) >> binary(mergeLoc(locOf(Nm), locOf(E)), "@", Nm, E) -->
    kw("@"), expression >> E.

  -- Definitions & statements

  definition:() >> ast --> cons[token].
  definition >> mkPublic(mergeLoc(.some(L), locOf(D)), D) -->
    kw("public") >> L, definition >> D.
  definition >> mkPrivate(mergeLoc(.some(L), locOf(D)), D) -->
    kw("private") >> L, definition >> D.
  definition >> unary(mergeLoc(.some(L), locOf(P)), "import", P) -->
    kw("import") >> L, importPkgSpec >> P.
  definition >> mkContractStmt(mergeLoc(.some(L), mergeLoc(.some(L1), L2)), Spec, Els) -->
    kw("contract") >> L,
    contractSpec >> Spec,
    expectId("::=", "contract definition"),
    lbr >> L1,
    typeStmtBody("}") >> Els,
    expectRgt("}", "contract body") >> L2.
  definition >> unary(mergeLoc(.some(L), locOf(Body)), "implementation", Body) -->
    kw("implementation") >> L, implSpec >> Body.
  definition >> unary(mergeLoc(.some(L), locOf(E)), "@", E) -->
    kw("@") >> L, expression >> E.
  definition >> D --> quantifiedTypeDef >> D.
  definition >> Eq -->
    lmb >> L1, pattern >> P, expectRgt("|]", "measure equation head") >> L2,
    ruleTail(unary(mergeLoc(.some(L1), L2), "[||]", P)) >> Eq.
  definition >> Eq -->
    [.tok(OLc, .idTok(Op))], { isExprPrefixDefOp(Op) },
    primaryPattern >> P,
    ruleTail(unary(mergeLoc(.some(OLc), locOf(P)), Op, P)) >> Eq.
  definition >> wrapTypeDefConstrain(Cs, D) -->
    hasConstraintBar, typeConstraints >> Cs, kw("|="), typeDefAfterPrefix >> D.
  definition >> D --> typeDefCore >> D.
  definition >> D --> defName >> Nm, defNameTail(Nm) >> D.
  definition >> D --> patternLedDef >> D.

  defNameTail:(ast) >> ast --> cons[token].
  defNameTail(Nm) >> mkTypeDeclaration(mergeLoc(locOf(Nm), locOf(T)), Nm, T) -->
    kw(":"), typeExpr >> T, ~peekInfixDefOp.
  defNameTail(Nm) >> mkDefn(mergeLoc(locOf(Nm), locOf(E)), Nm, E) -->
    kw("="), expression >> E.
  defNameTail(Nm) >> mkAssignment(mergeLoc(locOf(Nm), locOf(E)), Nm, E) -->
    kw(":="), expression >> E.
  defNameTail(Nm) >> mkMatch(mergeLoc(locOf(Nm), locOf(E)), Nm, E) -->
    kw(".="), expression >> E.
  defNameTail(Nm) >> binary(mergeLoc(locOf(Nm), locOf(E)), "@", Nm, E) -->
    kw("@"), expression >> E.
  defNameTail(Nm) >> D -->
    lp, patternList0 >> Ps, expectRgt(")", "rule arguments") >> L2,
    ruleOrGrammarTail(roundTerm(mergeLoc(locOf(Nm), L2), Nm, Ps)) >> D.
  defNameTail(Nm) >> D -->
    [.tok(_, .idTok(Op))], { isExprInfixDefOp(Op) },
    pairPattern >> RhsPtn,
    ruleTail(binary(mergeLoc(locOf(Nm), locOf(RhsPtn)), Op, Nm, RhsPtn)) >> D.
  defNameTail(Nm) >> D --> grammarHeadTail(Nm) >> D.

  -- Tuple var definitions `(A, B) = E`, parenthesized op heads `(P >>= F) => E` / `(return X) => E`,
  -- or infix operator equations with non-name LHS like `.priVate < .pUblic => .true`
  patternLedDef:() >> ast --> cons[token].
  patternLedDef >> D -->
    lp >> L1, [.tok(OLc, .idTok(Op))], { _ ?= isExprPrefixOp(Op) },
    primaryPattern >> P, rp >> L2,
    ruleTail(mkParen(mergeLoc(.some(L1), .some(L2)), unary(mergeLoc(.some(OLc), locOf(P)), Op, P))) >> D.
  patternLedDef >> D -->
    lp >> L1, pairPattern >> Lhs, [.tok(_, .idTok(Op))], { isExprInfixDefOp(Op) },
    pairPattern >> Rhs, rp >> L2,
    ruleTail(mkParen(mergeLoc(.some(L1), .some(L2)), binary(mergeLoc(locOf(Lhs), locOf(Rhs)), Op, Lhs, Rhs))) >> D.
  patternLedDef >> D -->
    pairPattern >> Lhs, patternLedDefTail(Lhs) >> D.

  patternLedDefTail:(ast) >> ast --> cons[token].
  patternLedDefTail(Lhs) >> mkDefn(mergeLoc(locOf(Lhs), locOf(E)), Lhs, E) -->
    kw("="), expression >> E.
  patternLedDefTail(Lhs) >> mkAssignment(mergeLoc(locOf(Lhs), locOf(E)), Lhs, E) -->
    kw(":="), expression >> E.
  patternLedDefTail(Lhs) >> mkMatch(mergeLoc(locOf(Lhs), locOf(E)), Lhs, E) -->
    kw(".="), expression >> E.
  patternLedDefTail(Lhs) >> D -->
    [.tok(_, .idTok(Op))], { isExprInfixDefOp(Op) },
    pairPattern >> Rhs,
    ruleTail(binary(mergeLoc(locOf(Lhs), locOf(Rhs)), Op, Lhs, Rhs)) >> D.

  ruleMods:(ast) >> ast --> cons[token].
  ruleMods(Hd) >> Out -->
    kw("where"), condition >> C,
    ruleMods(mkWhere(mergeLoc(locOf(Hd), locOf(C)), Hd, C)) >> Out.
  ruleMods(Hd) >> Out -->
    kw("default") >> L,
    ruleMods(unary(mergeLoc(locOf(Hd), .some(L)), "default", Hd)) >> Out.
  ruleMods(Hd) default >> Hd --> [].

  ruleTail:(ast) >> ast --> cons[token].
  ruleTail(Hd) >> D --> ruleMods(Hd) >> MHd, ruleBody(MHd) >> D.

  ruleBody:(ast) >> ast --> cons[token].
  ruleBody(Hd) >> equation(mergeLoc(locOf(Hd), locOf(E)), Hd, E) -->
    kw("=>"), expression >> E.
  ruleBody(Hd) >> binary(mergeLoc(locOf(Hd), locOf(A)), "do", Hd, A) -->
    kw("do"), singleAction >> A.
  ruleBody(Hd) >> mkProcBrace(Hd, BrLc, Acts) -->
    actionBraceBlock >> (BrLc, Acts).

  mkProcBrace:(ast, option[locn], cons[ast]) => ast.
  mkProcBrace(Hd, BrLc, Acts) where _ ?= isRoundTerm(Hd) =>
    braceTerm(mergeLoc(locOf(Hd), BrLc), Hd, Acts).
  mkProcBrace(Hd, BrLc, Acts) default =>
    binary(mergeLoc(locOf(Hd), BrLc), "do", Hd, brTuple(BrLc, Acts)).

  ruleOrGrammarTail:(ast) >> ast --> cons[token].
  ruleOrGrammarTail(Hd) >> D --> ruleMods(Hd) >> MHd, ruleOrGrammarBody(MHd) >> D.

  ruleOrGrammarBody:(ast) >> ast --> cons[token].
  ruleOrGrammarBody(Hd) >> D --> ruleBody(Hd) >> D.
  ruleOrGrammarBody(Hd) >> D --> grammarHeadAfterMods(Hd) >> D.

  grammarHeadTail:(ast) >> ast --> cons[token].
  grammarHeadTail(Hd) >> D --> ruleMods(Hd) >> MHd, grammarHeadAfterMods(MHd) >> D.

  grammarHeadAfterMods:(ast) >> ast --> cons[token].
  grammarHeadAfterMods(Hd) >> binary(mergeLoc(locOf(Hd), locOf(B)), "-->", MHdV, B) -->
    kw(">>"), expr(1248) >> (V, _),
    ruleMods(binary(mergeLoc(locOf(Hd), locOf(V)), ">>", Hd, V)) >> MHdV,
    expectId("-->", "grammar rule"),
    grammarBody >> B.
  grammarHeadAfterMods(Hd) >> binary(mergeLoc(locOf(Hd), locOf(B)), "-->", Hd, B) -->
    kw("-->"), grammarBody >> B.

  -- Type definitions, algebraic constructors, structs, contracts, implementations

  -- Type definitions: note ::= (1550) binds looser than ~~ (1240) and |= (1235),
  -- whereas ~> (1231) and <~ (999) bind tighter than ~~ and |= (matching opg.star).

  wrapTypeDefUQuant:(option[locn], cons[ast], ast) => ast.
  wrapTypeDefUQuant(Lc, Q, D) where (_, H, B) ?= isBinary(D, "::=") =>
    binary(mergeLoc(Lc, locOf(B)), "::=", reUQuant(mergeLoc(Lc, locOf(H)), Q, H), B).
  wrapTypeDefUQuant(Lc, Q, D) default => reUQuant(mergeLoc(Lc, locOf(D)), Q, D).

  wrapTypeDefXQuant:(option[locn], cons[ast], ast) => ast.
  wrapTypeDefXQuant(Lc, Q, D) where (_, H, B) ?= isBinary(D, "::=") =>
    binary(mergeLoc(Lc, locOf(B)), "::=", reXQuant(mergeLoc(Lc, locOf(H)), Q, H), B).
  wrapTypeDefXQuant(Lc, Q, D) default => reXQuant(mergeLoc(Lc, locOf(D)), Q, D).

  wrapTypeDefConstrain:(cons[ast], ast) => ast.
  wrapTypeDefConstrain(Cs, D) where (_, H, B) ?= isBinary(D, "::=") =>
    binary(mergeLoc(locOfList(Cs), locOf(B)), "::=", reConstrain(Cs, H), B).
  wrapTypeDefConstrain(Cs, D) default => reConstrain(Cs, D).

  quantifiedTypeDef:() >> ast --> cons[token].
  quantifiedTypeDef >> wrapTypeDefUQuant(.some(L), Q, D) -->
    kw("all") >> L, boundTypes >> Q, expectId("~~", "type definition"),
    typeDefAfterPrefix >> D.
  quantifiedTypeDef >> wrapTypeDefXQuant(.some(L), Q, D) -->
    kw("exists") >> L, boundTypes >> Q, expectId("~~", "type definition"),
    typeDefAfterPrefix >> D.

  typeDefAfterPrefix:() >> ast --> cons[token].
  typeDefAfterPrefix >> D --> quantifiedTypeDef >> D.
  typeDefAfterPrefix >> wrapTypeDefConstrain(Cs, D) -->
    hasConstraintBar, typeConstraints >> Cs, kw("|="), typeDefAfterPrefix >> D.
  typeDefAfterPrefix >> D --> typeDefCore >> D.

  typeDefCore:() >> ast --> cons[token].
  typeDefCore >> Out --> typeTemplate >> Hd, typeDefCoreTail(Hd) >> Out.

  typeDefCoreTail:(ast) >> ast --> cons[token].
  typeDefCoreTail(Hd) >> binary(mergeLoc(locOf(Hd), locOf(Body)), "::=", Hd, Body) -->
    kw("::="), typeDefRhs >> Body.
  typeDefCoreTail(Hd) >> binary(mergeLoc(locOf(Hd), locOf(Rhs)), "~>", Hd, Rhs) -->
    kw("~>"), typeExpr >> Rhs.
  typeDefCoreTail(Hd) >> binary(mergeLoc(locOf(Hd), locOf(Rhs)), "<~", Hd, Rhs) -->
    kw("<~"), typeExpr >> Rhs.

  typeTemplate:() >> ast --> cons[token].
  typeTemplate >> squareTerm(mergeLoc(.some(L), R), .nme(.some(L), "generator"), Args) -->
    kw("generator") >> L, lb, typeList1 >> Args, expectRgt("]", "type template") >> R.
  typeTemplate >> squareTerm(mergeLoc(locOf(Id), R), Id, Args) -->
    ident >> Id, lb, typeList1 >> Args, expectRgt("]", "type template") >> R.
  typeTemplate >> Id --> ident >> Id.

  typeDefRhs:() >> ast --> cons[token].
  typeDefRhs >> Alts -->
    optBar, algConstructor >> First, algConstructorRest(First) >> Alts.

  algConstructorRest:(ast) >> ast --> cons[token].
  algConstructorRest(Acc) >> Out -->
    bar, algConstructor >> Next,
    algConstructorRest(binary(mergeLoc(locOf(Acc), locOf(Next)), "|", Acc, Next)) >> Out.
  algConstructorRest(Acc) default >> Acc --> [].

  algConstructor:() >> ast --> cons[token].
  algConstructor >> reUQuant(mergeLoc(.some(L), locOf(C)), Q, C) -->
    kw("all") >> L, boundTypes >> Q, expectId("~~", "constructor"), algConstructor >> C.
  algConstructor >> reXQuant(mergeLoc(.some(L), locOf(C)), Q, C) -->
    kw("exists") >> L, boundTypes >> Q, expectId("~~", "constructor"), algConstructor >> C.
  algConstructor >> reConstrain(Cs, C) -->
    hasConstraintBar, typeConstraints >> Cs, kw("|="), algConstructor >> C.
  algConstructor >> Out -->
    dot >> L, ident >> Id, algConTail(L, Id) >> Out.
  algConstructor >> braceTerm(mergeLoc(locOf(Id), R), Id, Flds) -->
    ident >> Id, lbr, typeStmtBody("}") >> Flds, expectRgt("}", "struct fields") >> R.

  algConTail:(locn, ast) >> ast --> cons[token].
  algConTail(L, Id) >> mkEnumCon(mergeLoc(.some(L), R), Id, Args) -->
    lp, typeList0 >> Args, expectRgt(")", "constructor args") >> R.
  algConTail(L, Id) default >> unary(mergeLoc(.some(L), locOf(Id)), ".", Id) --> [].

  contractSpec:() >> ast --> cons[token].
  contractSpec >> reUQuant(mergeLoc(.some(L), locOf(S)), Q, S) -->
    kw("all") >> L, boundTypes >> Q, expectId("~~", "contract"), contractSpec >> S.
  contractSpec >> reXQuant(mergeLoc(.some(L), locOf(S)), Q, S) -->
    kw("exists") >> L, boundTypes >> Q, expectId("~~", "contract"), contractSpec >> S.
  contractSpec >> reConstrain(Cs, S) -->
    hasConstraintBar, typeConstraints >> Cs, kw("|="), contractSpec >> S.
  contractSpec >> S --> contractHead >> S.

  contractHead:() >> ast --> cons[token].
  contractHead >> squareTerm(mergeLoc(locOf(Id), R), Id, Args) -->
    ident >> Id, lb, contractTypeArgs >> Args, expectRgt("]", "contract args") >> R.

  contractTypeArgs:() >> cons[ast] --> cons[token].
  contractTypeArgs >> [mkDepends(mergeLoc(locOfList(Ls), locOfList(Rs)), Ls, Rs)] -->
    typeList1 >> Ls, kw("->>"), typeList1 >> Rs.
  contractTypeArgs >> Ts --> typeList1 >> Ts.

  locOfList:(cons[ast]) => option[locn].
  locOfList([]) => .none.
  locOfList([A]) => locOf(A).
  locOfList([A,..As]) => mergeLoc(locOf(A), locOfList(As)).

  implSpec:() >> ast --> cons[token].
  implSpec >> reUQuant(mergeLoc(.some(L), locOf(S)), Q, S) -->
    kw("all") >> L, boundTypes >> Q, expectId("~~", "implementation"), implSpec >> S.
  implSpec >> reXQuant(mergeLoc(.some(L), locOf(S)), Q, S) -->
    kw("exists") >> L, boundTypes >> Q, expectId("~~", "implementation"), implSpec >> S.
  implSpec >> reConstrain(Cs, S) -->
    hasConstraintBar, typeConstraints >> Cs, kw("|="), implSpec >> S.
  implSpec >> binary(mergeLoc(locOf(H), locOf(E)), "=>", H, E) -->
    contractHead >> H, expectId("=>", "implementation"), expression >> E.

  -- Types & constraints

  typeExpr:() >> ast --> cons[token].
  typeExpr >> reUQuant(mergeLoc(.some(L), locOf(T)), Q, T) -->
    kw("all") >> L, boundTypes >> Q, expectId("~~", "universal type"), typeExpr >> T.
  typeExpr >> reXQuant(mergeLoc(.some(L), locOf(T)), Q, T) -->
    kw("exists") >> L, boundTypes >> Q, expectId("~~", "existential type"), typeExpr >> T.
  typeExpr >> mkAsync(mergeLoc(.some(L), locOf(T)), T) -->
    kw("async") >> L, typeExpr >> T.
  typeExpr >> reConstrain(Cs, T) -->
    hasConstraintBar, typeConstraints >> Cs, kw("|="), typeExpr >> T.
  typeExpr >> T --> arrowType >> T.

  arrowType:() >> ast --> cons[token].
  arrowType >> Out --> typePrimary >> Lhs, arrowTypeTail(Lhs) >> Out.

  arrowTypeTail:(ast) >> ast --> cons[token].
  arrowTypeTail(Lhs) >> binary(mergeLoc(locOf(Lhs), locOf(S)), "-->",
                               binary(mergeLoc(locOf(Lhs), locOf(P)), ">>", Lhs, P), S) -->
    { _ ?= isRndTpl(Lhs) },
    kw(">>"), typeExpr >> P, expectId("-->", "grammar type"), typeExpr >> S.
  arrowTypeTail(Lhs) >> mkFuncType(mergeLoc(locOf(Lhs), locOf(Res)), Lhs, Res) -->
    { _ ?= isTpl(Lhs) },
    kw("=>"), typeExpr >> BaseRes, optThrows(BaseRes) >> Res.
  arrowTypeTail(Lhs) >> mkConstructorType(mergeLoc(locOf(Lhs), locOf(Res)), Lhs, Res) -->
    kw("<=>"), typeExpr >> Res.
  arrowTypeTail(Lhs) >> Out -->
    { _ ?= isRndTpl(Lhs) },
    lbr, rbr >> R,
    optThrows(mkPrcType(mergeLoc(locOf(Lhs), .some(R)), Lhs, .none)) >> Out.
  arrowTypeTail(Lhs) default >> Lhs --> [].

  optThrows:(ast) >> ast --> cons[token].
  optThrows(Base) >> binary(mergeLoc(locOf(Base), locOf(E)), "throws", Base, E) -->
    kw("throws"), typeExpr >> E.
  optThrows(Base) default >> Base --> [].

  typePrimary:() >> ast --> cons[token].
  typePrimary >> mkRef(mergeLoc(.some(L), locOf(T)), T) -->
    kw("ref") >> L, typePrimary >> T.
  typePrimary >> .nme(.some(L), "_") --> kw("_") >> L.
  typePrimary >> squareTerm(mergeLoc(.some(L), R), .nme(.some(L), "generator"), [T]) -->
    kw("generator") >> L, lb, typeExpr >> T, expectRgt("]", "generator type") >> R.
  typePrimary >> brTuple(mergeLoc(.some(L), R), Flds) -->
    lbr >> L, typeStmtBody("}") >> Flds, expectRgt("}", "record type") >> R.
  typePrimary >> rndTuple(mergeLoc(.some(L), R), Els) -->
    lp >> L, typeList0 >> Els, expectRgt(")", "tuple/grouped type") >> R.
  typePrimary >> unary(mergeLoc(.some(L), R), ".", rndTuple(mergeLoc(.some(Lp), R), Els)) -->
    dot >> L, lp >> Lp, typeList0 >> Els, expectRgt(")", "tuple type") >> R.
  typePrimary >> Out --> ident >> Id, typeIdentTail(Id) >> Out.

  typeIdentTail:(ast) >> ast --> cons[token].
  typeIdentTail(Id) >> squareTerm(mergeLoc(locOf(Id), R), Id, Args) -->
    lb, typeList1 >> Args, expectRgt("]", "type arguments") >> R.
  typeIdentTail(Id) >> Out -->
    dot, fieldIdent >> Fld,
    typeIdentTail(binary(mergeLoc(locOf(Id), locOf(Fld)), ".", Id, Fld)) >> Out.
  typeIdentTail(Id) default >> Id --> [].

  typeList0:() >> cons[ast] --> cons[token].
  typeList0 >> Ts --> typeExpr * comma >> Ts.

  typeList1:() >> cons[ast] --> cons[token].
  typeList1 >> Ts --> typeExpr + comma >> Ts.

  boundTypes:() >> cons[ast] --> cons[token].
  boundTypes >> Vs --> boundType + comma >> Vs.

  boundType:() >> ast --> cons[token].
  boundType >> mkTypeFunVar(mergeLoc(locOf(Id), .some(NLc)), Id, .int(.some(NLc), Ar)) -->
    ident >> Id, kw("/"), [.tok(NLc, .intTok(Ar))].
  boundType >> Id --> ident >> Id.

  typeConstraints:() >> cons[ast] --> cons[token].
  typeConstraints >> Cs --> typeConstraint + comma >> Cs.

  typeConstraint:() >> ast --> cons[token].
  typeConstraint >> mkRaises(mergeLoc(.some(L), locOf(T)), T) -->
    kw("raises") >> L, arrowType >> T.
  typeConstraint >> mkTypeExists(mergeLoc(locOf(T), locOf(F)), T, F) -->
    hasLtTildeAhead, typePrimary >> T, kw("<~"), typePrimary >> F.
  typeConstraint >> Out --> lp >> L, parenConstraintBody(L) >> Out.
  typeConstraint >> C --> contractHead >> C.

  parenConstraintBody:(locn) >> ast --> cons[token].
  parenConstraintBody(L) >> mkParen(mergeLoc(.some(L), .some(R)), binary(mergeLoc(locOf(Id), locOf(T)), ":", Id, T)) -->
    ident >> Id, kw(":"), typeExpr >> T, rp >> R.
  parenConstraintBody(L) >> mkParen(mergeLoc(.some(L), .some(R)), reConstrain(Pre, Inner)) -->
    hasConstraintBar, typeConstraints >> Pre, kw("|="), typeConstraint >> Inner, rp >> R.
  parenConstraintBody(L) >> mkParen(mergeLoc(.some(L), .some(R)), C) -->
    typeConstraint >> C, rp >> R.

  -- Patterns

  pattern:() >> ast --> cons[token].
  pattern >> Out --> pairPattern >> P, optWherePtn(P) >> Out.

  optWherePtn:(ast) >> ast --> cons[token].
  optWherePtn(P) >> mkWhere(mergeLoc(locOf(P), locOf(C)), P, C) -->
    kw("where"), condition >> C.
  optWherePtn(P) default >> P --> [].

  pairPattern:() >> ast --> cons[token].
  pairPattern >> Out --> annotPattern >> L, optPairPtn(L) >> Out.

  optPairPtn:(ast) >> ast --> cons[token].
  optPairPtn(L) >> mkPair(mergeLoc(locOf(L), locOf(R)), L, R) -->
    kw("->"), annotPattern >> R.
  optPairPtn(L) default >> L --> [].

  annotPattern:() >> ast --> cons[token].
  annotPattern >> Out --> liftPattern >> P, optTypeAnnotPtn(P) >> Out.

  optTypeAnnotPtn:(ast) >> ast --> cons[token].
  optTypeAnnotPtn(P) >> mkTypeAnnotation(mergeLoc(locOf(P), locOf(T)), P, T) -->
    kw(":"), typeExpr >> T.
  optTypeAnnotPtn(P) default >> P --> [].

  liftPattern:() >> ast --> cons[token].
  liftPattern >> Out --> primaryPattern >> P, optLiftPtn(P) >> Out.

  optLiftPtn:(ast) >> ast --> cons[token].
  optLiftPtn(P) >> binary(mergeLoc(locOf(P), locOf(R)), "?", P, R) -->
    kw("?"), primaryPattern >> R.
  optLiftPtn(P) default >> P --> [].

  forPattern:() >> ast --> cons[token].
  forPattern >> Out --> liftPattern >> L, optForPair(L) >> Out.

  optForPair:(ast) >> ast --> cons[token].
  optForPair(L) >> mkPair(mergeLoc(locOf(L), locOf(R)), L, R) -->
    kw("->"), liftPattern >> R.
  optForPair(L) default >> L --> [].

  primaryPattern:() >> ast --> cons[token].
  primaryPattern >> .nme(.some(L), "_") --> kw("_") >> L.
  primaryPattern >> N --> numericLit >> N.
  primaryPattern >> .chr(.some(L), Ch) --> [.tok(L, .chrTok(Ch))].
  primaryPattern >> Str --> stringLiteral >> Str.
  primaryPattern >> unary(mergeLoc(.some(L), locOf(N)), "-", N) -->
    kw("-") >> L, numericLit >> N.
  primaryPattern >> unary(mergeLoc(.some(L), locOf(P)), "?", P) -->
    kw("?") >> L, primaryPattern >> P.
  primaryPattern >> Out --> dot >> L, dotPtnTail(L) >> Out.
  primaryPattern >> rndTuple(mergeLoc(.some(L), .some(R)), Ps) -->
    lp >> L, patternList0 >> Ps, rp >> R.
  primaryPattern >> sqTuple(mergeLoc(.some(L), .some(R)), Els) -->
    lb >> L, seqPatternElems >> Els, rb >> R.
  primaryPattern >> brTuple(mergeLoc(.some(L), .some(R)), Flds) -->
    lbr >> L, recordPtnBody("}") >> Flds, rbr >> R.
  primaryPattern >> Out --> ident >> Id, identPtnTail(Id) >> Out.

  dotPtnTail:(locn) >> ast --> cons[token].
  dotPtnTail(L) >> unary(mergeLoc(.some(L), .some(R)), ".", rndTuple(mergeLoc(.some(Lp), .some(R)), Ps)) -->
    lp >> Lp, patternList0 >> Ps, rp >> R.
  dotPtnTail(L) >> Out --> ident >> Id, enumPtnTail(L, Id) >> Out.

  enumPtnTail:(locn, ast) >> ast --> cons[token].
  enumPtnTail(L, Id) >> mkEnumCon(mergeLoc(.some(L), .some(R)), Id, Ps) -->
    lp, patternList0 >> Ps, rp >> R.
  enumPtnTail(L, Id) default >> unary(mergeLoc(.some(L), locOf(Id)), ".", Id) --> [].

  identPtnTail:(ast) >> ast --> cons[token].
  identPtnTail(Id) >> mkBrTerm(mergeLoc(locOf(Id), .some(R)), Id, Flds) -->
    lbr, recordPtnBody("}") >> Flds, rbr >> R.
  identPtnTail(Id) >> roundTerm(mergeLoc(locOf(Id), .some(R)), Id, Ps) -->
    lp, patternList0 >> Ps, rp >> R.
  identPtnTail(Id) default >> Id --> [].

  patternList0:() >> cons[ast] --> cons[token].
  patternList0 >> Ps --> pattern * comma >> Ps.

  seqPatternElems:() >> cons[ast] --> cons[token].
  seqPatternElems >> [] --> peekRgt("]").
  seqPatternElems >> Els --> pattern >> First, seqPatternRest(First) >> Els.

  seqPatternRest:(ast) >> cons[ast] --> cons[token].
  seqPatternRest(Prev) >> [mkCons(mergeLoc(locOf(Prev), locOf(Tail)), Prev, Tail)] -->
    kw(",.."), pattern >> Tail.
  seqPatternRest(Prev) >> [Prev,..Rest] -->
    comma, pattern >> Next, seqPatternRest(Next) >> Rest.
  seqPatternRest(Prev) default >> [Prev] --> [].

  recordPtnBody:(string) >> cons[ast] --> cons[token].
  recordPtnBody(Close) >> [] --> peekRgt(Close).
  recordPtnBody(_) >> [] --> atEnd.
  recordPtnBody(Close) >> [F,..Fs] -->
    recordPtnField >> F,
    recordPtnTerm(astNeedsTerm(F), Close),
    recordPtnBody(Close) >> Fs.

  recordPtnTerm:(needsTerm, string) >> () --> cons[token].
  recordPtnTerm(_, _) >> () --> dotSpace.
  recordPtnTerm(_, Close) >> () --> peekRgt(Close).
  recordPtnTerm(.noNeed, _) >> () --> [].

  recordPtnField:() >> ast --> cons[token].
  recordPtnField >> mkDefn(mergeLoc(locOf(Id), locOf(P)), Id, P) -->
    ident >> Id, kw("="), pattern >> P.

  -- Expressions & conditions

  expression:() >> ast --> cons[token].
  expression >> binary(mergeLoc(locOf(B), locOf(S)), "-->", B, S) -->
    hasGrammarArrowAhead,
    grammarBody >> B,
    kw("-->"),
    expr(1248) >> (S, _).
  expression >> E --> expr(1250) >> (E, _).

  argExpr:() >> ast --> cons[token].
  argExpr >> E --> expr(1250) >> (E, _).

  condition:() >> ast --> cons[token].
  condition >> C --> expr(920) >> (C, _).

  expr:(integer) >> (ast, integer) --> cons[token].
  expr(MaxPr) >> Out -->
    exprLeft(MaxPr) >> (L, LPr),
    exprRight(L, LPr, MaxPr) >> Out.

  exprLeft:(integer) >> (ast, integer) --> cons[token].
  exprLeft(MaxPr) >> (mkLetDef(mergeLoc(.some(L), locOf(B)), Ds, B), 900) -->
    { 900 =< MaxPr },
    kw("let") >> L, lbr, thetaBody("}") >> Ds, expectRgt("}", "let definitions"),
    expectId("in", "let expression"), expr(900) >> (B, _).
  exprLeft(MaxPr) >> (mkLetRecDef(mergeLoc(.some(L), locOf(B)), Ds, B), 900) -->
    { 900 =< MaxPr },
    kw("let") >> L, lqbr, thetaBody(".}") >> Ds, expectRgt(".}", "let rec definitions"),
    expectId("in", "let rec expression"), expr(900) >> (B, _).
  exprLeft(MaxPr) >> (mkCaseExp(mergeLoc(.some(L), R), Sc, Arms), 901) -->
    { 901 =< MaxPr },
    kw("case") >> L, expr(899) >> (Sc, _),
    expectId("in", "case expression"),
    lbr, caseExpArms >> Arms, expectRgt("}", "case arms") >> R.
  exprLeft(MaxPr) >> (mkTry(mergeLoc(.some(L), R), Body, Arms), 0) -->
    { 1200 =< MaxPr },
    kw("try") >> L, expr(1198) >> (Body, _),
    expectId("catch", "try expression"),
    lbr, caseExpArms >> Arms, expectRgt("}", "try catch") >> R.
  exprLeft(MaxPr) >> (unary(mergeLoc(.some(L), BrLc), "valof", brTuple(BrLc, Acts)), 300) -->
    { 300 =< MaxPr },
    kw("valof") >> L, actionBraceBlock >> (BrLc, Acts).
  exprLeft(MaxPr) >> (unary(mergeLoc(.some(L), locOf(E)), "valof", E), 300) -->
    { 300 =< MaxPr },
    kw("valof") >> L, expr(299) >> (E, _).
  exprLeft(MaxPr) >> (unary(mergeLoc(.some(L), BrLc), "collect", brTuple(BrLc, Acts)), 300) -->
    { 300 =< MaxPr },
    kw("collect") >> L, actionBraceBlock >> (BrLc, Acts).
  exprLeft(MaxPr) >> (unary(mergeLoc(.some(L), BrLc), "do", brTuple(BrLc, Acts)), 200) -->
    { 200 =< MaxPr },
    kw("do") >> L, monadBraceBlock >> (BrLc, Acts).
  exprLeft(_) >> (mkGenerator(mergeLoc(.some(L), BrLc), reSeq(Acts)), 0) -->
    kw("generator") >> L, actionBraceBlock >> (BrLc, Acts).
  exprLeft(_) >> (mkTaskExp(mergeLoc(.some(L), BrLc), reSeq(Acts)), 0) -->
    kw("task") >> L, actionBraceBlock >> (BrLc, Acts).
  exprLeft(_) >> (mkFiberTerm(mergeLoc(.some(L), BrLc), reSeq(Acts)), 0) -->
    kw("fiber") >> L, actionBraceBlock >> (BrLc, Acts).
  exprLeft(MaxPr) >> (binary(mergeLoc(locOf(P), locOf(R)), ".=", P, R), 900) -->
    { 900 =< MaxPr },
    hasMatchOpAhead, pattern >> P, kw(".="), expr(899) >> (R, _).
  exprLeft(MaxPr) >> (binary(mergeLoc(locOf(P), locOf(R)), "?=", P, R), 900) -->
    { 900 =< MaxPr },
    hasMatchOpAhead, pattern >> P, kw("?="), expr(899) >> (R, _).
  exprLeft(MaxPr) >> (unary(mergeLoc(.some(L), locOf(A)), Op, A), PPr) -->
    [.tok(L, .idTok(Op))],
    { (PPr, PRgt) ?= isExprPrefixOp(Op) && PPr =< MaxPr },
    expr(PRgt) >> (A, _).
  exprLeft(MaxPr) >> Out -->
    lp >> L, parenExpr(L, MaxPr) >> Out.
  exprLeft(_) >> (E, 0) -->
    primaryExpr >> Base, postfixChain(Base) >> E.

  primaryExpr:() >> ast --> cons[token].
  primaryExpr >> N --> numericLit >> N.
  primaryExpr >> .chr(.some(L), Ch) --> [.tok(L, .chrTok(Ch))].
  primaryExpr >> Str --> stringLiteral >> Str.
  primaryExpr >> .nme(.some(L), "unreachable") --> kw("unreachable") >> L.
  primaryExpr >> .nme(.some(L), "_") --> kw("_") >> L.
  primaryExpr >> unary(mergeLoc(.some(L), locOf(E)), "ζ", E) -->
    kw("ζ") >> L, primaryExpr >> E.
  primaryExpr >> unary(mergeLoc(.some(L), locOf(E)), "zeta", E) -->
    kw("zeta") >> L, primaryExpr >> E.
  primaryExpr >> Out --> dot >> L, dotExprTail(L) >> Out.
  primaryExpr >> sqTuple(mergeLoc(.some(L), R), Els) -->
    lb >> L, seqExprElems >> Els, expectRgt("]", "sequence literal") >> R.
  primaryExpr >> unary(mergeLoc(.some(L), R), "[||]", E) -->
    lmb >> L, expression >> E, expectRgt("|]", "measure expression") >> R.
  primaryExpr >> mkTestComprehension(mergeLoc(.some(L), R), C) -->
    ltest >> L, condition >> C, expectRgt("?}", "test comprehension") >> R.
  primaryExpr >> mkIotaComprehension(mergeLoc(.some(L), R), E, C) -->
    liota >> L, expr(1250) >> (E, _), expectId("|", "iota comprehension"),
    condition >> C, expectRgt("!}", "iota comprehension") >> R.
  primaryExpr >> Out --> lbr >> L, braceExpr(L) >> Out.
  primaryExpr >> qbrTuple(mergeLoc(.some(L), R), Ds) -->
    lqbr >> L, thetaBody(".}") >> Ds, expectRgt(".}", "recursive record") >> R.
  primaryExpr >> Id --> ident >> Id.

  dotExprTail:(locn) >> ast --> cons[token].
  dotExprTail(L) >> unary(mergeLoc(.some(L), R), ".", rndTuple(mergeLoc(.some(Lp), R), Els)) -->
    lp >> Lp, argExprList0 >> Els, expectRgt(")", "tuple") >> R.
  dotExprTail(L) >> Out --> ident >> Id, enumExprTail(L, Id) >> Out.

  enumExprTail:(locn, ast) >> ast --> cons[token].
  enumExprTail(L, Id) >> mkEnumCon(mergeLoc(.some(L), R), Id, Args) -->
    lp, argExprList0 >> Args, expectRgt(")", "constructor args") >> R.
  enumExprTail(L, Id) default >> unary(mergeLoc(.some(L), locOf(Id)), ".", Id) --> [].

  -- Parenthesized expressions, tuples, operator values, grammar calls, and lambdas

  parenExpr:(locn, integer) >> (ast, integer) --> cons[token].
  parenExpr(L, MaxPr) >> Out -->
    rp >> R,
    parenAfterClose(rndTuple(mergeLoc(.some(L), .some(R)), []), MaxPr) >> Out.
  parenExpr(L, _) >> (E, 0) -->
    [.tok(OLc, .idTok(Op))], { isOperator(Op) }, rp >> R,
    postfixChain(rndTuple(mergeLoc(.some(L), .some(R)), [.nme(.some(OLc), Op)])) >> E.
  parenExpr(L, MaxPr) >> Out -->
    hasLambdaAfterParen(MaxPr),
    patternList0 >> Ps, rp >> R,
    parenAfterClose(rndTuple(mergeLoc(.some(L), .some(R)), Ps), MaxPr) >> Out.
  parenExpr(L, _) >> (E, 0) -->
    hasGrammarArrowInParen,
    grammarBody >> B, kw("-->"), expr(1248) >> (S, _),
    expectRgt(")", "grammar call") >> R,
    postfixChain(rndTuple(mergeLoc(.some(L), R), [binary(mergeLoc(locOf(B), locOf(S)), "-->", B, S)])) >> E.
  parenExpr(L, MaxPr) >> Out -->
    parenItem >> First, parenRest(L, First, MaxPr) >> Out.

  parenItem:() >> ast --> cons[token].
  parenItem >> Out --> expr(1250) >> (E, _), parenItemTail(E) >> Out.

  parenItemTail:(ast) >> ast --> cons[token].
  parenItemTail(E) >> mkWhere(mergeLoc(locOf(E), locOf(C)), E, C) -->
    kw("where"), condition >> C.
  parenItemTail(E) default >> E --> [].

  parenRest:(locn, ast, integer) >> (ast, integer) --> cons[token].
  parenRest(L, First, MaxPr) >> Out -->
    comma, parenItem + comma >> Rest, expectRgt(")", "tuple") >> R,
    parenAfterClose(rndTuple(mergeLoc(.some(L), R), [First,..Rest]), MaxPr) >> Out.
  parenRest(L, First, MaxPr) >> Out -->
    expectRgt(")", "parenthesized expression") >> R,
    parenAfterClose(rndTuple(mergeLoc(.some(L), R), [First]), MaxPr) >> Out.

  -- After closing `)`: check for lambda/proc tail first, else postfix chain
  parenAfterClose:(ast, integer) >> (ast, integer) --> cons[token].
  parenAfterClose(Tpl, MaxPr) >> Out -->
    ruleMods(Tpl) >> MHd, parenRuleBody(MHd, MaxPr) >> Out.
  parenAfterClose(Tpl, _) default >> (E, 0) -->
    postfixChain(Tpl) >> E.

  parenRuleBody:(ast, integer) >> (ast, integer) --> cons[token].
  parenRuleBody(MHd, MaxPr) >> (equation(mergeLoc(locOf(MHd), locOf(E)), MHd, E), 950) -->
    { 950 =< MaxPr }, kw("=>"), expr(950) >> (E, _).
  parenRuleBody(MHd, MaxPr) >> (binary(mergeLoc(locOf(MHd), locOf(A)), "do", MHd, A), 1200) -->
    { 1200 =< MaxPr }, kw("do"), singleAction >> A.
  parenRuleBody(MHd, _) >> (mkCaseArmBrace(MHd, BrLc, Acts), 0) -->
    actionBraceBlock >> (BrLc, Acts).

  -- Braced expressions: `{}`, `{ E | C }`, `{ F <* E <* Z | C }`, `{ K -> V,... }`, `{ def1. ... }`

  braceExpr:(locn) >> ast --> cons[token].
  braceExpr(L) >> brTuple(mergeLoc(.some(L), .some(R)), []) --> rbr >> R.
  braceExpr(L) >> brTuple(mergeLoc(.some(L), R), Ds) -->
    looksLikeThetaStart, thetaBody("}") >> Ds, expectRgt("}", "anonymous record") >> R.
  braceExpr(L) >> brTuple(mergeLoc(.some(L), R), [binary(mergeLoc(locOf(E), locOf(C)), "|", E, C)]) -->
    expr(1250) >> (E, _), bar, condition >> C, expectRgt("}", "comprehension") >> R.
  braceExpr(L) >> brTuple(mergeLoc(.some(L), .some(R)), [reComma([First,..Rest])]) -->
    mapEntry >> First, moreMapEntries >> Rest, rbr >> R.
  braceExpr(L) >> brTuple(mergeLoc(.some(L), R), Ds) -->
    thetaBody("}") >> Ds, expectRgt("}", "anonymous record") >> R.

  mapEntry:() >> ast --> cons[token].
  mapEntry >> mkPair(mergeLoc(locOf(K), locOf(V)), K, V) -->
    expr(889) >> (K, _), kw("->"), expr(889) >> (V, _).

  moreMapEntries:() >> cons[ast] --> cons[token].
  moreMapEntries >> [E,..Es] --> comma, mapEntry >> E, moreMapEntries >> Es.
  moreMapEntries default >> [] --> [].

  -- Sequence expression elements (`[E1, E2,..Tail]`) & argument lists

  argExprList0:() >> cons[ast] --> cons[token].
  argExprList0 >> Es --> argExpr * comma >> Es.

  seqExprElems:() >> cons[ast] --> cons[token].
  seqExprElems >> [] --> peekRgt("]").
  seqExprElems >> Els --> argExpr >> First, seqExprRest(First) >> Els.

  seqExprRest:(ast) >> cons[ast] --> cons[token].
  seqExprRest(Prev) >> [mkCons(mergeLoc(locOf(Prev), locOf(Tail)), Prev, Tail)] -->
    kw(",.."), argExpr >> Tail.
  seqExprRest(Prev) >> [Prev,..Rest] -->
    comma, argExpr >> Next, seqExprRest(Next) >> Rest.
  seqExprRest(Prev) default >> [Prev] --> [].

  -- Postfix chains on expressions

  postfixChain:(ast) >> ast --> cons[token].
  postfixChain(Lhs) >> Out -->
    lp >> L1, argExprList0 >> Args, expectRgt(")", "call arguments") >> L2,
    postfixChain(.app(mergeLoc(locOf(Lhs), L2), Lhs, rndTuple(mergeLoc(.some(L1), L2), Args))) >> Out.
  postfixChain(Lhs) >> Out -->
    lb >> L1, indexSpec >> Idx, expectRgt("]", "index/slice") >> L2,
    postfixChain(.app(mergeLoc(locOf(Lhs), L2), Lhs, sqTuple(mergeLoc(.some(L1), L2), Idx))) >> Out.
  postfixChain(Lhs) >> Out -->
    { _ ?= isName(Lhs) },
    lbr >> L1, thetaBody("}") >> Ds, expectRgt("}", "record literal") >> L2,
    postfixChain(.app(mergeLoc(locOf(Lhs), L2), Lhs, brTuple(mergeLoc(.some(L1), L2), Ds))) >> Out.
  postfixChain(Lhs) >> Out -->
    { _ ?= isName(Lhs) },
    lqbr >> L1, thetaBody(".}") >> Ds, expectRgt(".}", "recursive record literal") >> L2,
    postfixChain(.app(mergeLoc(locOf(Lhs), L2), Lhs, qbrTuple(mergeLoc(.some(L1), L2), Ds))) >> Out.
  postfixChain(Lhs) >> Out -->
    dot, fieldIdent >> Fld,
    postfixChain(binary(mergeLoc(locOf(Lhs), locOf(Fld)), ".", Lhs, Fld)) >> Out.
  postfixChain(Lhs) >> Out -->
    dot, [.tok(ILc, .intTok(Ix))],
    postfixChain(binary(mergeLoc(locOf(Lhs), .some(ILc)), ".", Lhs, .int(.some(ILc), Ix))) >> Out.
  postfixChain(Lhs) >> Out -->
    kw("!") >> _, lb >> L2, indexSpec >> Idx, expectRgt("]", "ref index") >> L3,
    postfixChain(binary(mergeLoc(locOf(Lhs), L3), "!", Lhs, sqTuple(mergeLoc(.some(L2), L3), Idx))) >> Out.
  postfixChain(Lhs) >> Out -->
    kw("!") >> L1,
    postfixChain(unary(mergeLoc(locOf(Lhs), .some(L1)), "!", Lhs)) >> Out.
  postfixChain(Lhs) >> Out -->
    kw("!!") >> L1,
    postfixChain(unary(mergeLoc(locOf(Lhs), .some(L1)), "!!", Lhs)) >> Out.
  postfixChain(Lhs) default >> Lhs --> [].

  indexSpec:() >> cons[ast] --> cons[token].
  indexSpec >> [] --> peekRgt("]").
  indexSpec >> [unary(mergeLoc(.some(L), locOf(K)), "~", K)] -->
    kw("~") >> L, expr(904) >> (K, _), peekRgt("]").
  indexSpec >> [Out] --> expr(1200) >> (E, _), indexSpecTail(E) >> Out.

  indexSpecTail:(ast) >> ast --> cons[token].
  indexSpecTail(E) >> binary(mergeLoc(locOf(E), locOf(T)), ":", E, T) -->
    kw(":"), expr(1200) >> (T, _).
  indexSpecTail(E) default >> E --> [].

  -- Expression right-hand precedence climbing

  exprRight:(ast, integer, integer) >> (ast, integer) --> cons[token].
  exprRight(Lhs, LftPr, MaxPr) >> Out -->
    { 400 =< MaxPr && 399 >= LftPr },
    kw("::"), typePrimary >> T,
    exprRight(mkCoercion(mergeLoc(locOf(Lhs), locOf(T)), Lhs, T), 400, MaxPr) >> Out.
  exprRight(Lhs, LftPr, MaxPr) >> Out -->
    { 920 =< MaxPr && 919 >= LftPr },
    kw("??"), condThenExpr >> Th,
    expectId("||", "conditional expression"),
    expr(920) >> (El, _),
    exprRight(mkConditional(mergeLoc(locOf(Lhs), locOf(El)), Lhs, Th, El), 920, MaxPr) >> Out.
  exprRight(Lhs, LftPr, MaxPr) >> Out -->
    { 975 =< MaxPr && 974 >= LftPr && _ ?= isFieldAcc(Lhs) },
    kw("="), expr(974) >> (Val, _),
    exprRight(binary(mergeLoc(locOf(Lhs), locOf(Val)), "=", Lhs, Val), 975, MaxPr) >> Out.
  exprRight(Lhs, LftPr, MaxPr) >> Out -->
    { 1250 =< MaxPr && 1249 >= LftPr && (_ ?= isBinary(Lhs, "..<") || _ ?= isBinary(Lhs, "..>")) },
    kw(":"), expr(1249) >> (Step, _),
    exprRight(binary(mergeLoc(locOf(Lhs), locOf(Step)), ":", Lhs, Step), 1250, MaxPr) >> Out.
  exprRight(Lhs, LftPr, MaxPr) >> Out -->
    { 1250 =< MaxPr && 1249 >= LftPr },
    kw(":"), typeExpr >> T,
    exprRight(mkTypeAnnotation(mergeLoc(locOf(Lhs), locOf(T)), Lhs, T), 1250, MaxPr) >> Out.
  exprRight(Lhs, LftPr, MaxPr) >> Out -->
    [.tok(_, .idTok(Op))],
    { (ILft, IPr, IRgt) ?= isExprInfixOp(Op) && IPr =< MaxPr && ILft >= LftPr },
    legalExprStart(IRgt),
    expr(IRgt) >> (Rhs, _),
    exprRight(binary(mergeLoc(locOf(Lhs), locOf(Rhs)), Op, Lhs, Rhs), IPr, MaxPr) >> Out.
  exprRight(Lhs, LftPr, MaxPr) >> Out -->
    [.tok(OLc, .idTok(Op))],
    { (PLft, PPr) ?= isExprPostfixOp(Op) && PPr =< MaxPr && PLft >= LftPr },
    canFollowPostfix(PPr),
    exprRight(unary(mergeLoc(locOf(Lhs), .some(OLc)), Op, Lhs), PPr, MaxPr) >> Out.
  exprRight(Lhs, LftPr, _) default >> (Lhs, LftPr) --> [].

  -- Then-branch of `??`: allows nested `C2 ?? T2 || E2` while stopping at outer `||`
  condThenExpr:() >> ast --> cons[token].
  condThenExpr >> Out --> expr(919) >> (L, _), optNestedCond(L) >> Out.

  optNestedCond:(ast) >> ast --> cons[token].
  optNestedCond(L) >> mkConditional(mergeLoc(locOf(L), locOf(El)), L, Th, El) -->
    kw("??"), condThenExpr >> Th,
    expectId("||", "nested conditional expression"),
    condThenExpr >> El.
  optNestedCond(L) default >> L --> [].

  -- Actions

  reSeq:(cons[ast]) => ast.
  reSeq([]) => brTuple(.none, []).
  reSeq([A]) => A.
  reSeq([A,..As]) => let{
    Rest = reSeq(As)
  } in binary(mergeLoc(locOf(A), locOf(Rest)), ";", A, Rest).

  normActList:(cons[ast]) => cons[ast].
  normActList([]) => [].
  normActList([A]) => [A].
  normActList(As) => [reSeq(As)].

  actionBraceBlock:() >> (option[locn], cons[ast]) --> cons[token].
  actionBraceBlock >> (mergeLoc(.some(L), .some(R)), []) --> lbr >> L, rbr >> R.
  actionBraceBlock >> (mergeLoc(.some(L), R), normActList(Els)) -->
    lbr >> L, actBlockElems >> Els, expectRgt("}", "action block") >> R.

  actBlockElems:() >> cons[ast] --> cons[token].
  actBlockElems >> [] --> peekRgt("}").
  actBlockElems >> [] --> atEnd.
  actBlockElems >> [Seq,..Rest] -->
    actSeq >> Seq,
    actBlockMore(astNeedsTerm(Seq)) >> Rest.

  actBlockMore:(needsTerm) >> cons[ast] --> cons[token].
  actBlockMore(_) >> Rest --> dotSpace, actBlockElems >> Rest.
  actBlockMore(_) >> [] --> peekRgt("}").
  actBlockMore(_) >> [] --> atEnd.
  actBlockMore(.noNeed) >> Rest --> actBlockElems >> Rest.
  actBlockMore(.needOne) >> Rest -->
    ~peekRgt("}"), ~atEnd,
    peekLoc >> Lc, { err("missing ';' in action block", Lc) },
    actBlockElems >> Rest.
  actBlockMore(_) default >> [] --> [].

  monadBraceBlock:() >> (option[locn], cons[ast]) --> cons[token].
  monadBraceBlock >> (mergeLoc(.some(L), .some(R)), []) --> lbr >> L, rbr >> R.
  monadBraceBlock >> (mergeLoc(.some(L), R), normActList(Els)) -->
    lbr >> L, monadBlockElems >> Els, expectRgt("}", "do block") >> R.

  monadBlockElems:() >> cons[ast] --> cons[token].
  monadBlockElems >> [] --> peekRgt("}").
  monadBlockElems >> [] --> atEnd.
  monadBlockElems >> [Seq,..Rest] -->
    monadSeq >> Seq,
    monadBlockMore(astNeedsTerm(Seq)) >> Rest.

  monadBlockMore:(needsTerm) >> cons[ast] --> cons[token].
  monadBlockMore(_) >> Rest --> dotSpace, monadBlockElems >> Rest.
  monadBlockMore(_) >> [] --> peekRgt("}").
  monadBlockMore(_) >> [] --> atEnd.
  monadBlockMore(.noNeed) >> Rest --> monadBlockElems >> Rest.
  monadBlockMore(.needOne) >> Rest -->
    ~peekRgt("}"), ~atEnd,
    peekLoc >> Lc, { err("missing ';' in do block", Lc) },
    monadBlockElems >> Rest.
  monadBlockMore(_) default >> [] --> [].

  actSeq:() >> ast --> cons[token].
  actSeq >> Out --> singleAction >> First, actSeqRest(First) >> Out.

  actSeqRest:(ast) >> ast --> cons[token].
  actSeqRest(First) >> actionSeq(mergeLoc(locOf(First), locOf(Rest)), First, Rest) -->
    semi, ~peekRgt("}"), actSeq >> Rest.
  actSeqRest(First) >> unary(mergeLoc(locOf(First), .some(S)), ";", First) -->
    semi >> S.
  actSeqRest(First) default >> First --> [].

  monadSeq:() >> ast --> cons[token].
  monadSeq >> Out --> monadAction >> First, monadSeqRest(First) >> Out.

  monadSeqRest:(ast) >> ast --> cons[token].
  monadSeqRest(First) >> actionSeq(mergeLoc(locOf(First), locOf(Rest)), First, Rest) -->
    semi, ~peekRgt("}"), monadSeq >> Rest.
  monadSeqRest(First) >> unary(mergeLoc(locOf(First), .some(S)), ";", First) -->
    semi >> S.
  monadSeqRest(First) default >> First --> [].

  monadAction:() >> ast --> cons[token].
  monadAction >> brTuple(BrLc, Acts) --> monadBraceBlock >> (BrLc, Acts).
  monadAction >> Out -->
    kw("if") >> L, condition >> C,
    expectId("then", "if action"), monadAction >> Th,
    optElseMonadAction(L, C, Th) >> Out.
  monadAction >> mkLift(mergeLoc(locOf(P), locOf(E)), P, E) -->
    hasMonadLiftAhead, pattern >> P, kw("<-"), expression >> E.
  monadAction >> A --> singleAction >> A.

  optElseMonadAction:(locn, ast, ast) >> ast --> cons[token].
  optElseMonadAction(L, C, Th) >> mkIfThenElse(mergeLoc(.some(L), locOf(El)), C, Th, El) -->
    kw("else"), monadAction >> El.
  optElseMonadAction(L, C, Th) default >> mkIfThen(mergeLoc(.some(L), locOf(Th)), C, Th) --> [].

  singleAction:() >> ast --> cons[token].
  singleAction >> brTuple(BrLc, Acts) --> actionBraceBlock >> (BrLc, Acts).
  singleAction >> Out -->
    kw("if") >> L, condition >> C,
    expectId("then", "if action"), singleAction >> Th,
    optElseAction(L, C, Th) >> Out.
  singleAction >> mkWhileDo(mergeLoc(.some(L), locOf(B)), C, B) -->
    kw("while") >> L, condition >> C,
    expectId("do", "while loop"), singleAction >> B.
  singleAction >> mkForComprehension(mergeLoc(.some(L), locOf(B)), P, C, B) -->
    kw("for") >> L, lbr, pattern >> P, bar, condition >> C,
    expectRgt("}", "for comprehension"), expectId("do", "for loop"), singleAction >> B.
  singleAction >> Out -->
    kw("for") >> L, forPattern >> P, forLoopTail(L, P) >> Out.
  singleAction >> mkCaseExp(mergeLoc(.some(L), R), Sc, Arms) -->
    kw("case") >> L, expr(899) >> (Sc, _),
    expectId("in", "case action"),
    lbr, caseActionArms >> Arms, expectRgt("}", "case action arms") >> R.
  singleAction >> mkTry(mergeLoc(.some(L), R), Body, Arms) -->
    kw("try") >> L, singleAction >> Body,
    expectId("catch", "try action"),
    lbr, caseActionArms >> Arms, expectRgt("}", "try catch") >> R.
  singleAction >> mkLetDef(mergeLoc(.some(L), locOf(B)), Ds, B) -->
    kw("let") >> L, lbr, thetaBody("}") >> Ds, expectRgt("}", "let action defs"),
    expectId("in", "let action"), singleAction >> B.
  singleAction >> mkLetRecDef(mergeLoc(.some(L), locOf(B)), Ds, B) -->
    kw("let") >> L, lqbr, thetaBody(".}") >> Ds, expectRgt(".}", "let rec action defs"),
    expectId("in", "let rec action"), singleAction >> B.
  singleAction >> mkValis(mergeLoc(.some(L), locOf(E)), E) --> kw("valis") >> L, expression >> E.
  singleAction >> mkElemis(mergeLoc(.some(L), locOf(E)), E) --> kw("elemis") >> L, expression >> E.
  singleAction >> mkThrow(mergeLoc(.some(L), locOf(E)), E) --> kw("throw") >> L, expression >> E.
  singleAction >> unary(mergeLoc(.some(L), locOf(E)), "return", E) --> kw("return") >> L, expression >> E.
  singleAction >> unary(mergeLoc(.some(L), locOf(E)), "yield", E) --> kw("yield") >> L, expression >> E.
  singleAction >> unary(mergeLoc(.some(L), locOf(C)), "assert", C) --> kw("assert") >> L, expr(1239) >> (C, _).
  singleAction >> unary(mergeLoc(.some(L), locOf(E)), "show", E) --> kw("show") >> L, expression >> E.
  singleAction >> unary(mergeLoc(.some(L), locOf(Lb)), "break", Lb) --> kw("break") >> L, ident >> Lb.
  singleAction >> .nme(.some(L), "unreachable") --> kw("unreachable") >> L.
  singleAction >> unary(mergeLoc(.some(L), locOf(E)), "suspend", E) --> kw("suspend") >> L, expression >> E.
  singleAction >> mkBrTerm(mergeLoc(locOf(Id), BrLc), Id, Acts) -->
    ident >> Id, peekLabeledBlock, actionBraceBlock >> (BrLc, Acts).
  singleAction >> Out --> expr(974) >> (Lhs, _), actionTail(Lhs) >> Out.

  optElseAction:(locn, ast, ast) >> ast --> cons[token].
  optElseAction(L, C, Th) >> mkIfThenElse(mergeLoc(.some(L), locOf(El)), C, Th, El) -->
    kw("else"), singleAction >> El.
  optElseAction(L, C, Th) default >> mkIfThen(mergeLoc(.some(L), locOf(Th)), C, Th) --> [].

  forLoopTail:(locn, ast) >> ast --> cons[token].
  forLoopTail(L, P) >> mkForIn(mergeLoc(.some(L), locOf(B)), P, Coll, B) -->
    kw("in"), expr(1198) >> (Coll, _), expectId("do", "for-in loop"), singleAction >> B.
  forLoopTail(L, P) >> mkForDo(mergeLoc(.some(L), locOf(B)), P, Gen, B) -->
    kw(":"), expr(1198) >> (Gen, _), expectId("do", "for-generator loop"), singleAction >> B.

  actionTail:(ast) >> ast --> cons[token].
  actionTail(Lhs) >> mkDefn(mergeLoc(locOf(Lhs), locOf(R)), Lhs, R) -->
    kw("="), expression >> R.
  actionTail(Lhs) >> mkAssignment(mergeLoc(locOf(Lhs), locOf(R)), Lhs, R) -->
    kw(":="), expression >> R.
  actionTail(Lhs) >> mkTypeDeclaration(mergeLoc(locOf(Lhs), locOf(T)), Lhs, T) -->
    kw(":"), typeExpr >> T.
  actionTail(Lhs) default >> Lhs --> [].

  -- Case and try/catch arms

  caseExpArms:() >> cons[ast] --> cons[token].
  caseExpArms >> [First,..Rest] --> optBar, caseExpArm >> First, moreCaseExpArms >> Rest, optDot.

  moreCaseExpArms:() >> cons[ast] --> cons[token].
  moreCaseExpArms >> [A,..Rest] --> bar, caseExpArm >> A, moreCaseExpArms >> Rest.
  moreCaseExpArms default >> [] --> [].

  caseExpArm:() >> ast --> cons[token].
  caseExpArm >> equation(mergeLoc(locOf(MHd), locOf(E)), MHd, E) -->
    pattern >> P, ruleMods(P) >> MHd, expectId("=>", "case arm"), expression >> E.

  caseActionArms:() >> cons[ast] --> cons[token].
  caseActionArms >> [First,..Rest] --> optBar, caseActionArm >> First, moreCaseActionArms >> Rest, optDot.

  moreCaseActionArms:() >> cons[ast] --> cons[token].
  moreCaseActionArms >> [A,..Rest] --> bar, caseActionArm >> A, moreCaseActionArms >> Rest.
  moreCaseActionArms default >> [] --> [].

  caseActionArm:() >> ast --> cons[token].
  caseActionArm >> mkCaseArmBrace(Id, BrLc, Acts) -->
    ident >> Id, peekArmBrace, actionBraceBlock >> (BrLc, Acts).
  caseActionArm >> Out --> pattern >> P, ruleMods(P) >> MHd, caseActionArmBody(MHd) >> Out.

  caseActionArmBody:(ast) >> ast --> cons[token].
  caseActionArmBody(Hd) >> binary(mergeLoc(locOf(Hd), locOf(A)), "do", Hd, A) -->
    kw("do"), singleAction >> A.
  caseActionArmBody(Hd) >> mkCaseArmBrace(Hd, BrLc, Acts) -->
    actionBraceBlock >> (BrLc, Acts).
  caseActionArmBody(Hd) >> equation(mergeLoc(locOf(Hd), locOf(A)), Hd, A) -->
    kw("=>"), singleAction >> A.

  mkCaseArmBrace:(ast, option[locn], cons[ast]) => ast.
  mkCaseArmBrace(Hd, BrLc, Acts) where _ ?= isRndTpl(Hd) =>
    braceTerm(mergeLoc(locOf(Hd), BrLc), Hd, Acts).
  mkCaseArmBrace(Hd, BrLc, Acts) default =>
    binary(mergeLoc(locOf(Hd), BrLc), "do", Hd, brTuple(BrLc, Acts)).

  -- Grammar rules meta-grammar

  grammarBody:() >> ast --> cons[token].
  grammarBody >> Out --> grSeq >> First, grDisjRest(First) >> Out.

  grDisjRest:(ast) >> ast --> cons[token].
  grDisjRest(Acc) >> Out -->
    bar, grSeq >> Next,
    grDisjRest(binary(mergeLoc(locOf(Acc), locOf(Next)), "|", Acc, Next)) >> Out.
  grDisjRest(Acc) default >> Acc --> [].

  grSeq:() >> ast --> cons[token].
  grSeq >> Out --> grProd >> First, grSeqRest(First) >> Out.

  grSeqRest:(ast) >> ast --> cons[token].
  grSeqRest(First) >> mkComma(mergeLoc(locOf(First), locOf(Rest)), First, Rest) -->
    comma, grSeq >> Rest.
  grSeqRest(First) default >> First --> [].

  grProd:() >> ast --> cons[token].
  grProd >> Out --> grPrefix >> Base, optGrProd(Base) >> Out.

  optGrProd:(ast) >> ast --> cons[token].
  optGrProd(Base) >> binary(mergeLoc(locOf(Base), locOf(P)), ">>", Base, P) -->
    kw(">>"), pattern >> P.
  optGrProd(Base) default >> Base --> [].

  grPrefix:() >> ast --> cons[token].
  grPrefix >> negated(mergeLoc(.some(L), locOf(B)), B) --> kw("~") >> L, grPrefix >> B.
  grPrefix >> unary(mergeLoc(.some(L), locOf(B)), "*>", B) --> kw("*>") >> L, grPrefix >> B.
  grPrefix >> unary(mergeLoc(.some(L), locOf(B)), "?", B) --> kw("?") >> L, grPrefix >> B.
  grPrefix >> B --> grRep >> B.

  grRep:() >> ast --> cons[token].
  grRep >> Out --> grAtom >> Base, grRepTail(Base) >> Out.

  grRepTail:(ast) >> ast --> cons[token].
  grRepTail(Base) >> binary(mergeLoc(locOf(Base), locOf(Sep)), "*", Base, Sep) -->
    kw("*"), grAtom >> Sep.
  grRepTail(Base) >> unary(mergeLoc(locOf(Base), .some(S)), "*", Base) -->
    kw("*") >> S.
  grRepTail(Base) >> binary(mergeLoc(locOf(Base), locOf(Sep)), "+", Base, Sep) -->
    kw("+"), grAtom >> Sep.
  grRepTail(Base) >> unary(mergeLoc(locOf(Base), .some(S)), "+", Base) -->
    kw("+") >> S.
  grRepTail(Base) default >> Base --> [].

  grAtom:() >> ast --> cons[token].
  grAtom >> sqTuple(mergeLoc(.some(L), R), Ps) -->
    lb >> L, patternList0 >> Ps, expectRgt("]", "grammar terminal") >> R.
  grAtom >> Str --> stringLiteral >> Str.
  grAtom >> brTuple(mergeLoc(.some(L), R), [C]) -->
    lbr >> L, condition >> C, expectRgt("}", "grammar guard") >> R.
  grAtom >> mkParen(mergeLoc(.some(L), R), B) -->
    lp >> L, grammarBody >> B, expectRgt(")", "grouped grammar body") >> R.
  grAtom >> Out --> ident >> Id, grNonTermArgs(Id) >> Out.

  grNonTermArgs:(ast) >> ast --> cons[token].
  grNonTermArgs(Id) >> roundTerm(mergeLoc(locOf(Id), R), Id, Args) -->
    lp, argExprList0 >> Args, expectRgt(")", "non-terminal args") >> R.
  grNonTermArgs(Id) default >> Id --> [].

  -- Expression-only operator tables (partitioned from structural keywords)

  isExprPrefixOp:(string) => option[(integer, integer)].
  isExprPrefixOp(Op) => case Op in {
    | "-" => .some((300, 299))
    | "~" => .some((905, 904))
    | "ref" => .some((899, 898))
    | "$$" => .some((305, 304))
    | "?" => .some((300, 299))
    | "??" => .some((950, 949))
    | ".~." => .some((650, 649))
    | ".+." => .some((700, 699))
    | "throw" => .some((897, 896))
    | "suspend" => .some((899, 898))
    | "return" => .some((930, 929))
    | "trace" => .some((140, 139))
    | _ default => .none
  }

  isExprInfixOp:(string) => option[(integer, integer, integer)].
  isExprInfixOp(Op) => case Op in {
    | "trace" => .some((139, 140, 139))
    | "?" => .some((299, 300, 299))
    | "•" => .some((450, 450, 449))
    | "••" => .some((450, 450, 449))
    | "**" => .some((600, 600, 599))
    | "<*" => .some((600, 600, 599))
    | ".<<." => .some((600, 600, 599))
    | ".>>." => .some((600, 600, 599))
    | ".>>>." => .some((600, 600, 599))
    | ".#." => .some((600, 600, 599))
    | "*" => .some((700, 700, 699))
    | "/" => .some((700, 700, 699))
    | "%" => .some((700, 700, 699))
    | "/\\" => .some((700, 700, 699))
    | "\\" => .some((700, 700, 699))
    | "\\+" => .some((700, 700, 699))
    | "\\-" => .some((700, 700, 699))
    | ".&." => .some((700, 700, 699))
    | ".<." => .some((699, 700, 699))
    | "+" => .some((720, 720, 719))
    | "-" => .some((720, 720, 719))
    | "++" => .some((719, 720, 720))
    | "+++" => .some((719, 720, 720))
    | "+=" => .some((719, 720, 719))
    | "-=" => .some((719, 720, 719))
    | ".^." => .some((720, 720, 719))
    | ".|." => .some((720, 720, 719))
    | "\\/" => .some((720, 720, 719))
    | "⊕" => .some((720, 720, 719))
    | "..<" => .some((749, 750, 749))
    | "..>" => .some((749, 750, 749))
    | "#" => .some((759, 760, 759))
    | "^//" => .some((800, 800, 799))
    | "->" => .some((889, 890, 889))
    | "suspend" => .some((898, 899, 898))
    | "resume" => .some((898, 899, 898))
    | "==" => .some((899, 900, 899))
    | "~=" => .some((899, 900, 899))
    | "<" => .some((899, 900, 899))
    | "=<" => .some((899, 900, 899))
    | ">" => .some((899, 900, 899))
    | ">=" => .some((899, 900, 899))
    | ".=" => .some((899, 900, 899))
    | "?=" => .some((899, 900, 899))
    | "in" => .some((899, 900, 900))
    | "*>" => .some((904, 905, 904))
    | "&&" => .some((909, 910, 910))
    | "||" => .some((919, 920, 920))
    | ">>=" => .some((949, 950, 950))
    | "//" => .some((960, 960, 959))
    | "//+" => .some((960, 960, 959))
    | "///" => .some((960, 960, 959))
    | "^/" => .some((960, 960, 959))
    | "?|" => .some((960, 960, 959))
    | _ default => .none
  }

  isExprPostfixOp:(string) => option[(integer, integer)].
  isExprPostfixOp("*") => .some((699, 700)).
  isExprPostfixOp("+") => .some((699, 700)).
  isExprPostfixOp(_) default => .none.

  -- Non-keyword prefix/infix operators allowed as equation/procedure heads
  isExprPrefixDefOp:(string) => boolean.
  isExprPrefixDefOp(Op) => _ ?= isExprPrefixOp(Op) && ~keyword(Op).

  isExprInfixDefOp:(string) => boolean.
  isExprInfixDefOp(Op) => _ ?= isExprInfixOp(Op) && ~keyword(Op).
}
