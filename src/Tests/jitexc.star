test.jitexc{
  import star.
  import star.assert.

  -- High register pressure (8+ live integer locals across sIDiv and sIMod without
  -- intermediate safepoints) plus div-by-zero unwind.
  divPressure:raises errorCode |= (integer,integer,integer,integer,integer,integer,integer,integer) => integer.
  divPressure(A,B,C,D,E,F,G,H) => valof{
    T1 = _int_plus(A, B);
    T2 = _int_plus(C, D);
    T3 = _int_plus(E, F);
    S = _int_plus(_int_plus(T1, T2), T3);
    Q = _int_div(S, G);
    R = _int_mod(S, H);
    valis _int_plus(_int_plus(_int_plus(_int_plus(A, B), _int_plus(C, D)),
                              _int_plus(_int_plus(E, F), _int_plus(G, H))),
                    _int_plus(_int_plus(_int_plus(T1, T2), T3), _int_plus(Q, R)))
  }

  -- Occupies all 8 non-RAX/RDX regs ({RDI=tok, RSI=A, RCX=C, R8=D, R9=E, RBX=K2, R10=K3, R11=K4})
  -- while retiring K1(RAX) and B(RDX) via S=_int_plus(K1, B) right before sIDiv:
  -- at sIDiv: freeRegs={RAX,RDX}, nonAxDx==0 -> divisor=RAX, borrowedRcx=True, left=C(RCX);
  -- Q takes RDX, so at sIMod: freeRegs={RAX}, rdxInUse=True, borrowedRcx=True, left=C(RCX).
  divBorrowedRcx:raises errorCode |= (integer,integer,integer,integer,integer,integer,integer) => integer.
  divBorrowedRcx(A,B,C,D,E,F,G) => valof{
    K1 = 101;
    K2 = 102;
    K3 = 103;
    K4 = 104;
    S = _int_plus(K1, B);
    Q = _int_div(C, G);
    R = _int_mod(C, G);
    valis _int_plus(_int_plus(_int_plus(A, C), _int_plus(D, E)),
                    _int_plus(_int_plus(F, G),
                              _int_plus(_int_plus(S, K2), _int_plus(_int_plus(K3, K4), _int_plus(Q, R)))))
  }

  -- Same 8 non-RAX/RDX regs occupied, then K5=105 takes RAX leaving ONLY RDX free:
  -- at sIDiv: freeRegs={RDX}, raxInUse=True, nonAxDx==0 -> divisor=RDX, borrowedRcx=True, left=C(RCX).
  divBorrowedRdx:raises errorCode |= (integer,integer,integer,integer,integer,integer,integer) => integer.
  divBorrowedRdx(A,B,C,D,E,F,G) => valof{
    K1 = 101;
    K2 = 102;
    K3 = 103;
    K4 = 104;
    S = _int_plus(K1, B);
    K5 = 105;
    Q = _int_div(C, G);
    R = _int_mod(C, G);
    valis _int_plus(_int_plus(_int_plus(A, C), _int_plus(D, E)),
                    _int_plus(_int_plus(F, G),
                              _int_plus(_int_plus(_int_plus(S, K2), _int_plus(K3, K4)),
                                        _int_plus(K5, _int_plus(Q, R)))))
  }

  -- Safepoint-free try body (try token stays register-resident) unwinding via sIDiv / sIMod.
  regTryDiv:(integer,integer) => integer.
  regTryDiv(X,Y) => valof{
    try{
      valis _int_div(X, Y)
    } catch {
      .divZero do valis -999
      | _ do valis -1
    }
  }

  regTryMod:(integer,integer) => integer.
  regTryMod(X,Y) => valof{
    try{
      valis _int_mod(X, Y)
    } catch {
      .divZero do valis -888
      | _ do valis -1
    }
  }

  -- Explicit sThrow helper and caller.
  throwCode:raises errorCode |= (integer) => integer.
  throwCode(X) => valof{
    if _int_lt(X, 0) then
      throw .eINVAL;
    valis _int_times(X, 2)
  }

  catchThrow:(integer) => string.
  catchThrow(X) => valof{
    try{
      _ = throwCode(X);
      valis "ok"
    } catch {
      .eINVAL do valis "eINVAL"
      | (_:errorCode) do valis "other"
    }
  }

  -- Multi-scope sPopTry: leaving two nested try scopes via valis without leaking TryFrames.
  multiPopTry:(integer) => integer.
  multiPopTry(X) => valof{
    try{
      try{
        if _int_lt(0, X) then
          valis _int_times(X, 3)
      } catch {
        (_:errorCode) do { valis -1 }
      };
      valis 0
    } catch {
      (_:errorCode) do { valis -2 }
    }
  }

  -- Deeply nested live TryFrames (> old MaxTryDepth=64), normal exit and unwind.
  deepErr ::= .deepBoom.

  deepTry:raises errorCode |= (integer,boolean) => integer.
  deepTry(0, DoThrow) => (DoThrow ?? throw .eINVAL || 0).
  deepTry(N, DoThrow) => valof{
    try{
      valis _int_plus(1, deepTry(_int_minus(N, 1), DoThrow))
    } catch {
      | .deepBoom do valis -1
    }
  }

  -- Cross-fiber sThrow unwind (findAndUnwindTry -> dropStack) and fiber-internal
  -- catch via a suspended cancelation closure.
  fiberThrowBody:raises errorCode |= (fiber[integer,integer],integer) => integer.
  fiberThrowBody(F, N) => valof{
    Nx = F suspend N;
    if _int_lt(Nx, 0) then
      throw .eINVAL;
    valis _int_plus(N, Nx)
  }

  fiberThrowCheck:(integer) => integer.
  fiberThrowCheck(X) => valof{
    try{
      F = _fiber(fiberThrowBody);
      V1 = F resume 10;
      assert V1 == 10;
      valis F resume X
    } catch {
      .eINVAL do valis -99
      | (_:errorCode) do valis -1
    }
  }

  cancelEvt ::= .cVal(integer) | .cFn((){}).
  cancelEx ::= .cancel.

  cancelFiber:(integer) => fiber[cancelEvt,cancelEvt].
  cancelFiber(Limit) => _fiber((Tsk, _) => valof{
    try{
      case Tsk suspend .cFn((){ throw .cancel }) in {
        | .cFn(C) do C()
        | .cVal(N) do valis .cVal(N)
      };
      unreachable
    } catch {
      .cancel do valis .cVal(Limit)
    }
  }).

  cancelCheck:(integer,boolean) => integer.
  cancelCheck(Limit, DoCancel) => valof{
    CC = cancelFiber(Limit);
    case CC resume .cVal(0) in {
      | .cFn(C) do {
        Res = (DoCancel ?? CC resume .cFn(C) || CC resume .cVal(7));
        case Res in {
          | .cVal(V) do valis V
          | _ do valis -1
        }
      }
      | _ do valis -2
    }
  }

  -- Exact errorCode payload from sEscapeX abnormal return (verifies RTV not clobbered).
  rsxExact:(string) => string.
  rsxExact(S) => valof{
    try{
      _ = _str2int(S);
      valis "ok"
    } catch {
      .eINVAL do valis "eINVAL"
      | .divZero do valis "divZero"
      | (_:errorCode) do valis "other"
    }
  }

  -- sEscapeX with escape argument S allocated into R10 (X16):
  -- A..E (RSI..R9) + tok (RDI) + K1 (RAX) + K2 (RBX) are all live when S is defined,
  -- so S gets R10 (X16), then A..E/K1/K2 retire into U (memory, live across sEscapeX)
  -- before _str2int(S). Verifies X86_64 sEscapeX does not clobber R10 before
  -- loadEscapeArguments and preserves the normal return value.
  escXR10:raises errorCode |= (integer,integer,integer,integer,integer) => integer.
  escXR10(A,B,C,D,E) => valof{
    K1 = 101;
    K2 = 102;
    S = "42";
    U = _int_plus(_int_plus(_int_plus(A, B), _int_plus(C, D)),
                  _int_plus(E, _int_plus(K1, K2)));
    N = _str2int(S);
    valis _int_plus(U, N)
  }

  escXR10Throw:raises errorCode |= (integer,integer,integer,integer,integer) => integer.
  escXR10Throw(A,B,C,D,E) => valof{
    K1 = 101;
    K2 = 102;
    S = "not_a_number";
    U = _int_plus(_int_plus(_int_plus(A, B), _int_plus(C, D)),
                  _int_plus(E, _int_plus(K1, K2)));
    N = _str2int(S);
    valis _int_plus(U, N)
  }

  -- Cross-call sEscapeX throw (try token passed in parameter A[0]) with caller locals
  -- live across the call into both normal and catch paths.
  escXCallee:raises errorCode |= (string) => integer.
  escXCallee(S) => _int_plus(_str2int(S), 10).

  escXCallerLive:(integer,integer,string) => integer.
  escXCallerLive(X,Y,S) => valof{
    L1 = _int_times(X, 7);
    L2 = _int_plus(Y, 13);
    try{
      N = escXCallee(S);
      valis _int_plus(_int_plus(L1, L2), N)
    } catch {
      .eINVAL do valis _int_minus(L1, L2)
      | (_:errorCode) do valis -1
    }
  }

  -- Non-throwing sEscape with both discarded and used results.
  escNonThrow:(string,string) => integer.
  escNonThrow(A,B) => valof{
    _ = _str_concat(A, B);
    S = _str_concat(A, B);
    valis _str_len(S)
  }

  -- sFAbs with live integer values (no intermediate safepoints; exercises allocated scratch reg).
  fabsLive:(integer,integer,integer,integer,integer,integer,float) => (float,integer).
  fabsLive(A,B,C,D,E,F,X) => valof{
    K1 = 11;
    K2 = 12;
    K3 = 13;
    K4 = 14;
    Ab = _flt_abs(X);
    valis (Ab, _int_plus(_int_plus(_int_plus(A, B), _int_plus(C, D)),
                         _int_plus(_int_plus(E, F), _int_plus(_int_plus(K1, K2), _int_plus(K3, K4)))))
  }

  -- High-register-pressure sOCall: exercises closure argument shuffle with 6 live args
  -- and a live closure across the call (verifies X16/R10 is not clobbered).
  makeAdder:(integer) => (integer,integer,integer,integer,integer,integer) => integer.
  makeAdder(Base) => (A,B,C,D,E,F) =>
    _int_plus(Base, _int_plus(_int_plus(A, _int_times(B, 2)),
                              _int_plus(_int_plus(_int_times(C, 3), _int_times(D, 4)),
                                        _int_plus(_int_times(E, 5), _int_times(F, 6))))).

  ocallPressure:((integer,integer,integer,integer,integer,integer)=>integer,
                 integer,integer,integer,integer,integer,integer) => integer.
  ocallPressure(Fn,A,B,C,D,E,F) => valof{
    R1 = Fn(A, B, C, D, E, F);
    R2 = Fn(F, E, D, C, B, A);
    valis _int_plus(_int_plus(R1, R2), _int_plus(_int_plus(A, B), _int_plus(_int_plus(C, D), _int_plus(E, F))))
  }

  -- Safepoint-free 7-arg cyclic tail-call permutation (6 reg args + 1 stack arg).
  rot7:(integer,integer,integer,integer,integer,integer,integer,integer) => integer.
  rot7(0,A,B,C,D,E,F,G) =>
    _int_plus(_int_plus(A, _int_times(B, 10)),
              _int_plus(_int_plus(_int_times(C, 100), _int_times(D, 1000)),
                        _int_plus(_int_plus(_int_times(E, 10000), _int_times(F, 100000)),
                                  _int_times(G, 1000000)))).
  rot7(N,A,B,C,D,E,F,G) => rot7(_int_minus(N, 1), B, C, D, E, F, G, A).

  -- Safepoint-free tail call with 4 extra live temps occupying RAX/RBX/R10/R11 at the
  -- sTCall site so shuffleVars has ZERO free registers and breaks the reg cycle via xchg.
  rotZeroFree:(integer,integer,integer,integer,integer,integer,integer,integer,integer,integer) => integer.
  rotZeroFree(0,A,B,C,D,E,F,G,H,I) =>
    _int_plus(_int_plus(_int_plus(A, _int_times(B, 10)), _int_plus(_int_times(C, 100), _int_times(D, 1000))),
              _int_plus(_int_plus(_int_times(E, 10000), _int_times(F, 100000)),
                        _int_plus(_int_plus(G, H), I))).
  rotZeroFree(N,A,B,C,D,E,F,G,H,I) => valof{
    N1 = _int_minus(N, 1);
    T1 = _int_plus(F, 1);
    T2 = _int_plus(G, 1);
    T3 = 103;
    valis rotZeroFree(N1, B, C, D, E, A, T1, T2, T3, I)
  }

  -- Exhausts all 12 allocatable ARM64 regs (X0..X11) and all 10 X86_64 regs at sTCall
  -- while rotating 7 register args (A..G -> X1..X7 on ARM64) with zero free registers.
  rotZeroFree12:(integer,integer,integer,integer,integer,integer,integer,integer,
                 integer,integer,integer,integer,integer) => integer.
  rotZeroFree12(0,A,B,C,D,E,F,G,H,I,J,K,L) =>
    _int_plus(_int_plus(_int_plus(A, _int_times(B, 10)), _int_plus(_int_times(C, 100), _int_times(D, 1000))),
              _int_plus(_int_plus(_int_times(E, 10000), _int_times(F, 100000)),
                        _int_plus(_int_times(G, 1000000),
                                  _int_plus(_int_plus(H, I), _int_plus(_int_plus(J, K), L))))).
  rotZeroFree12(N,A,B,C,D,E,F,G,H,I,J,K,L) => valof{
    N1 = _int_minus(N, 1);
    T1 = _int_plus(H, 1);
    T2 = _int_plus(I, 1);
    T3 = _int_plus(J, 1);
    T4 = 104;
    valis rotZeroFree12(N1, B, C, D, E, F, G, A, T1, T2, T3, T4, L)
  }

  -- Allocate floats in a tight loop through sFMod to force GC during fltMod.
  -- 1.0e14 has ULP 0.015625 so +_int2flt(N) is exact; 10^14 mod 3 == 1, so each
  -- triple of consecutive N contributes (2 + 0 + 1) = 3.0 -> exact sum == N.
  fmodGc:raises errorCode |= (integer,float) => float.
  fmodGc(0, Acc) => Acc.
  fmodGc(N, Acc) => fmodGc(_int_minus(N, 1), _flt_plus(Acc, _flt_mod(_flt_plus(1.0e14, _int2flt(N)), 3.0))).

  -- Zero-free-register sTry, sPopTry, and sThrow on X86_64:
  -- A..F occupy all 6 arg regs, K1..K4 occupy RAX/RBX/R10/R11 (all 10 allocatable regs live)
  -- right across sTry, normal sPopTry (mem-resident token), and sThrow.
  tryZeroFree:(integer,integer,integer,integer,integer,integer,boolean) => integer.
  tryZeroFree(A,B,C,D,E,F,DoThrow) => valof{
    K1 = 101;
    K2 = 102;
    K3 = 103;
    K4 = 104;
    try{
      if DoThrow then
        throw -1;
      valis _int_plus(_int_plus(_int_plus(A, B), _int_plus(C, D)),
                      _int_plus(_int_plus(E, F), _int_plus(_int_plus(K1, K2), _int_plus(K3, K4))))
    } catch {
      (Err:integer) do
        valis _int_plus(Err, _int_plus(_int_plus(_int_plus(A, B), _int_plus(C, D)),
                                       _int_plus(_int_plus(E, F), _int_plus(_int_plus(K1, K2), _int_plus(K3, K4)))))
    }
  }

  -- One free reg at sTry (donated to token -> reg-resident token), then 0 free regs at sPopTry.
  tryOneFreeRegTok:(integer,integer,integer,integer,integer,integer,boolean) => integer.
  tryOneFreeRegTok(A,B,C,D,E,F,DoThrow) => valof{
    K1 = 101;
    K2 = 102;
    K3 = 103;
    try{
      K4 = 104;
      if DoThrow then
        throw 1 + 2;
      valis _int_plus(_int_plus(_int_plus(A, B), _int_plus(C, D)),
                      _int_plus(_int_plus(E, F), _int_plus(_int_plus(K1, K2), _int_plus(K3, K4))))
    } catch {
      (Err:integer) do valis Err
    }
  }

  -- Loosened throw precedence: non-atomic expressions as throw operand without parentheses.
  throwExprPrec:(integer) => string.
  throwExprPrec(Mode) => valof{
    try{
      if Mode == 0 then
        throw "err:" ++ "concat"
      else if Mode == 1 then
        throw _int2str(-7)
      else
        valis "ok"
    } catch {
      (S:string) do valis S
    }
  }

  -- High-arity callee (16 args -> 10 stack-spilled args) called inside nested sTry across
  -- multiple glueOnStack segments while allocating heap terms to stress stackCheck + GC.
  wideCallee:(integer,integer,integer,integer,integer,integer,integer,integer,
              integer,integer,integer,integer,integer,integer,integer,integer) => integer.
  wideCallee(A1,A2,A3,A4,A5,A6,A7,A8,A9,A10,A11,A12,A13,A14,A15,A16) =>
    _int_plus(_int_plus(_int_plus(_int_plus(A1, A2), _int_plus(A3, A4)),
                        _int_plus(_int_plus(A5, A6), _int_plus(A7, A8))),
              _int_plus(_int_plus(_int_plus(A9, A10), _int_plus(A11, A12)),
                        _int_plus(_int_plus(A13, A14), _int_plus(A15, A16)))).

  deepWideTry:raises errorCode |= (integer,boolean) => integer.
  deepWideTry(0, DoThrow) => (DoThrow ?? throw .eINVAL || 0).
  deepWideTry(N, DoThrow) => valof{
    try{
      Pair = (N, _int_plus(N, 1));
      W = wideCallee(1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1);
      Sub = deepWideTry(_int_minus(N, 1), DoThrow);
      valis _int_plus(_int_plus(W, Sub), _int_minus(Pair.1, Pair.0))
    } catch {
      | .deepBoom do valis -1
    }
  }

  -- NaN comparisons must all evaluate to .false.
  fltNanCheck:(float) => boolean.
  fltNanCheck(Big) => valof{
    Inf = _flt_times(Big, Big);
    Nan = _flt_minus(Inf, Inf);
    valis ~_flt_lt(Nan, 1.0) && ~_flt_lt(1.0, Nan) && ~_flt_lt(Nan, Nan) &&
          ~_flt_ge(Nan, 1.0) && ~_flt_ge(1.0, Nan) && ~_flt_eq(Nan, Nan)
  }

  main:(){}.
  main(){
    try{
      _jit_compile("#(__pkg__)@divPressure", 9);
      _jit_compile("#(__pkg__)@divBorrowedRcx", 8);
      _jit_compile("#(__pkg__)@divBorrowedRdx", 8);
      _jit_compile("#(__pkg__)@regTryDiv", 2);
      _jit_compile("#(__pkg__)@regTryMod", 2);
      _jit_compile("#(__pkg__)@throwCode", 2);
      _jit_compile("#(__pkg__)@catchThrow", 1);
      _jit_compile("#(__pkg__)@multiPopTry", 1);
      _jit_compile("#(__pkg__)@deepTry", 3);
      _jit_compile("#(__pkg__)@fiberThrowBody", 3);
      _jit_compile("#(__pkg__)@fiberThrowCheck", 1);
      _jit_compile("#(__pkg__)@cancelFiber", 1);
      _jit_compile("#(__pkg__)@cancelCheck", 2);
      _jit_compile("#(__pkg__)@rsxExact", 1);
      _jit_compile("#(__pkg__)@escXR10", 6);
      _jit_compile("#(__pkg__)@escXR10Throw", 6);
      _jit_compile("#(__pkg__)@escXCallee", 2);
      _jit_compile("#(__pkg__)@escXCallerLive", 3);
      _jit_compile("#(__pkg__)@escNonThrow", 2);
      _jit_compile("#(__pkg__)@fabsLive", 7);
      _jit_compile("#(__pkg__)@makeAdder", 1);
      _jit_compile("#(__pkg__)@ocallPressure", 7);
      _jit_compile("#(__pkg__)@rot7", 8);
      _jit_compile("#(__pkg__)@rotZeroFree", 10);
      _jit_compile("#(__pkg__)@rotZeroFree12", 13);
      _jit_compile("#(__pkg__)@fmodGc", 3);
      _jit_compile("#(__pkg__)@tryZeroFree", 7);
      _jit_compile("#(__pkg__)@tryOneFreeRegTok", 7);
      _jit_compile("#(__pkg__)@throwExprPrec", 1);
      _jit_compile("#(__pkg__)@wideCallee", 16);
      _jit_compile("#(__pkg__)@deepWideTry", 3);
      _jit_compile("#(__pkg__)@fltNanCheck", 1)
    } catch {
      (_:errorCode) do { assert .false }
    };

    -- Normal high-pressure div/mod: T1=3, T2=7, T3=11, sum=21; Q=21/4=5, R=21%5=1
    -- total = (1+2+3+4+5+6+4+5) + (3+7+11) + 5 + 1 = 30 + 21 + 6 = 57
    try{
      assert divPressure(1,2,3,4,5,6,4,5) == 57
    } catch {
      (_:errorCode) do { assert .false }
    };

    -- Borrowed-RCX (freeRegs={RAX,RDX} at sIDiv -> divisor=RAX; freeRegs={RAX} at sIMod -> rdxInUse+borrowedRcx):
    -- S=101+2=103; C=47, G=6 -> Q=7, R=5; total = (1+47+4+5+6+6) + (103+102+103+104) + 7 + 5 = 69 + 412 + 12 = 493
    try{
      assert divBorrowedRcx(1,2,47,4,5,6,6) == 493
    } catch {
      (_:errorCode) do { assert .false }
    };

    -- Borrowed-RCX with RAX live (freeRegs={RDX} at sIDiv -> divisor=RDX, raxInUse+borrowedRcx, left=RCX):
    -- S=103, K5=105; total = 493 + 105 = 598
    try{
      assert divBorrowedRdx(1,2,47,4,5,6,6) == 598
    } catch {
      (_:errorCode) do { assert .false }
    };

    -- Div-by-zero unwind in divBorrowedRcx and divBorrowedRdx (G == 0)
    CaughtB = valof{
      try{
        _ = divBorrowedRcx(1,2,47,4,5,6,0);
        valis .false
      } catch {
        .divZero do valis .true
        | _ do valis .false
      }
    };
    assert CaughtB;

    CaughtD = valof{
      try{
        _ = divBorrowedRdx(1,2,47,4,5,6,0);
        valis .false
      } catch {
        .divZero do valis .true
        | _ do valis .false
      }
    };
    assert CaughtD;

    -- Div-by-zero unwind under high register pressure (G == 0)
    CaughtG = valof{
      try{
        _ = divPressure(1,2,3,4,5,6,0,5);
        valis .false
      } catch {
        .divZero do valis .true
        | _ do valis .false
      }
    };
    assert CaughtG;

    -- Mod-by-zero unwind under high register pressure (H == 0)
    CaughtH = valof{
      try{
        _ = divPressure(1,2,3,4,5,6,4,0);
        valis .false
      } catch {
        .divZero do valis .true
        | _ do valis .false
      }
    };
    assert CaughtH;

    -- Negative signs and register-resident try-token unwind
    assert regTryDiv(-7, 2) == -3;
    assert regTryDiv(7, -2) == -3;
    assert regTryDiv(-7, -2) == 3;
    assert regTryDiv(7, 0) == -999;

    assert regTryMod(-7, 2) == -1;
    assert regTryMod(7, -2) == 1;
    assert regTryMod(-7, -2) == -1;
    assert regTryMod(7, 0) == -888;

    -- Explicit sThrow
    assert catchThrow(5) == "ok";
    assert catchThrow(-1) == "eINVAL";

    -- Multi-scope sPopTry (> 64 iterations catches leaked TryFrames)
    for Ix in 1..<400 do{
      assert multiPopTry(Ix) == Ix * 3;
      assert multiPopTry(0) == 0
    };

    -- Deeply nested live TryFrames (> 64 live frames simultaneously)
    try{
      assert deepTry(200, .false) == 200
    } catch {
      (_:errorCode) do { assert .false }
    };
    DeepCaught = valof{
      try{
        _ = deepTry(200, .true);
        valis .false
      } catch {
        .eINVAL do valis .true
        | (_:errorCode) do valis .false
      }
    };
    assert DeepCaught;

    -- Cross-fiber sThrow unwind (dropStack) and fiber-internal cancelation catch
    assert fiberThrowCheck(5) == 15;
    assert fiberThrowCheck(-1) == -99;
    assert cancelCheck(42, .true) == 42;
    assert cancelCheck(42, .false) == 7;

    -- Exact sEscapeX error payload & R10/zero-free-reg sEscapeX regression
    assert rsxExact("not_an_int") == "eINVAL";
    assert rsxExact("42") == "ok";
    try{
      -- (1+2+3+4+5) + (101+102) + 42 = 15 + 203 + 42 = 260
      assert escXR10(1, 2, 3, 4, 5) == 260
    } catch {
      (_:errorCode) do { assert .false }
    };
    CaughtEsc = valof{
      try{
        _ = escXR10Throw(1, 2, 3, 4, 5);
        valis .false
      } catch {
        .eINVAL do valis .true
        | (_:errorCode) do valis .false
      }
    };
    assert CaughtEsc;

    -- Cross-call sEscapeX (token in A[0]) with caller locals live across call/throw
    assert escXCallerLive(10, 5, "32") == 130;
    assert escXCallerLive(10, 5, "bad") == 52;

    -- Non-throwing sEscape (discarded + used results)
    assert escNonThrow("hello", "world") == 10;

    -- sFAbs under live integer pressure: |-3.5| == 3.5 and live sum == 71
    (AbV, LiveSum) = fabsLive(1,2,3,4,5,6,-3.5);
    assert AbV - 3.5 < 1.0e-9 && AbV - 3.5 > -1.0e-9;
    assert LiveSum == 71;

    -- High-pressure sOCall: Base=100, R1=100+1+4+9+16+25+36=191, R2=100+6+10+12+12+10+6=156
    -- total = 191 + 156 + 21 = 368
    Fn = makeAdder(100);
    assert ocallPressure(Fn, 1, 2, 3, 4, 5, 6) == 368;

    -- 7 rotations return to original order (1..7); 1 rotation shifts left by 1
    assert rot7(7, 1, 2, 3, 4, 5, 6, 7) == 7654321;
    assert rot7(1, 1, 2, 3, 4, 5, 6, 7) == 1765432;

    -- Zero-free-reg cyclic permutation: 5 rotations restore (1,2,3,4,5), F=5, G=5, H=103, I=0
    -- (1+20+300+4000+50000) + (5*100000) + (5+103+0) = 54321 + 500000 + 108 = 554429
    assert rotZeroFree(5, 1, 2, 3, 4, 5, 0, 0, 0, 0) == 554429;
    -- 1 rotation: (2,3,4,5,1), F=1, G=1, H=103, I=0 -> (2+30+400+5000+10000) + 100000 + 104 = 115536
    assert rotZeroFree(1, 1, 2, 3, 4, 5, 0, 0, 0, 0) == 115536;

    -- 12-register zero-free cyclic permutation (exhausts ARM64 X0..X11 and X86_64)
    assert rotZeroFree12(7, 1, 2, 3, 4, 5, 6, 7, 0, 0, 0, 0, 5) == 7654451;
    assert rotZeroFree12(1, 1, 2, 3, 4, 5, 6, 7, 0, 0, 0, 0, 5) == 1765544;

    -- sFMod GC stress loop: 300000 iterations (~2.4M float words > 2M-word nursery)
    try{
      Sum = fmodGc(300000, 0.0);
      Diff = Sum - 300000.0;
      assert Diff < 1.0e-6 && Diff > -1.0e-6
    } catch {
      (_:errorCode) do { assert .false }
    };

    -- Zero-free-reg sTry/sPopTry/sThrow & 1-free-reg token donation
    -- (1+2+3+4+5+6) + (101+102+103+104) = 21 + 410 = 431
    assert tryZeroFree(1, 2, 3, 4, 5, 6, .false) == 431;
    assert tryZeroFree(1, 2, 3, 4, 5, 6, .true) == 430;
    assert tryOneFreeRegTok(1, 2, 3, 4, 5, 6, .false) == 431;
    assert tryOneFreeRegTok(1, 2, 3, 4, 5, 6, .true) == 3;

    -- Loosened throw precedence
    assert throwExprPrec(0) == "err:concat";
    assert throwExprPrec(1) == "-7";
    assert throwExprPrec(2) == "ok";

    -- Multi-segment glueOnStack + 16-arg call inside nested sTry + unwind
    -- Each frame adds W=16 + (Pair.1 - Pair.0)=1 = 17; 400 * 17 = 6800
    try{
      assert deepWideTry(400, .false) == 6800
    } catch {
      (_:errorCode) do { assert .false }
    };
    WideCaught = valof{
      try{
        _ = deepWideTry(400, .true);
        valis .false
      } catch {
        .eINVAL do valis .true
        | (_:errorCode) do valis .false
      }
    };
    assert WideCaught;

    -- NaN float comparisons
    assert fltNanCheck(1.0e308)
  }
}
