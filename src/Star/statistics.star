star.statistics{
  import star.
  import star.heap.

  isFinite:(float)=>boolean.
  isFinite(X) => _flt_eq(X,X) && ~_flt_eq(X,largest) && ~_flt_eq(X,smallest).

  minNormal:float.
  minNormal = _ldexp(1.0,-1022).

  -- Scaled double-double difference: (X - (MHi + MLo)) / N1 without X - MHi overflow
  ddScaledDiff:raises exception |= (float,float,float,float)=>(float,float).
  ddScaledDiff(X,MHi,MLo,N1) => valof{
    (Qx1,QxE) = two_div(X,N1);
    (Qm1,QmE) = two_div(MHi,N1);
    (QHi,QLo1) = two_sum(Qx1,-Qm1);
    valis two_sum(QHi,QLo1 + (QxE - QmE) - MLo/N1)
  }

  -- function that implemens one step of average
  meanStep:(float,(float,float,float))=>(float,float,float).
  meanStep(X,(N,Lo,Hi)) => valof{
    try{
      N1 = N+1.0;
      if ~isFinite(Hi) then
        valis (N1,0.0,(isFinite(X) ?? Hi || Hi + X))
      else if ~isFinite(X) then
        valis (N1,0.0,X)
      else {
        -- mu <- mu + (X - mu) / n, preserving precision and avoiding overflow in X - mu
        (D1,E1) = two_sum(X,-Hi);
        (DHi,DLo) = (isFinite(D1) ?? two_sum(D1,E1-Lo) || (D1,0.0));
        if ~isFinite(DHi) then {
          (QHi,QLo) = ddScaledDiff(X,Hi,Lo,N1);
          (SHi,E2) = two_sum(Hi,QHi);
          (Hi1,Lo1) = two_sum(SHi,Lo+E2+QLo);
          valis (N1,Lo1,Hi1)
        } else {
          (QHi,QLo1) = two_div(DHi,N1);
          QLo = QLo1 + DLo/N1;
          (SHi,E2) = two_sum(Hi,QHi);
          (Hi1,Lo1) = two_sum(SHi,Lo+E2+QLo);
          valis (N1,Lo1,Hi1)
        }
      }
    } catch {
      (_:exception) do unreachable
    }
  }

  public mean:all c ~~ iter[c->>float], raises exception |= (c)=>float.
  mean(C) => valof{
    (N,Lo,Hi) = _iter(C,(0.0,0.0,0.0),meanStep);
    if _flt_eq(N,0.0) then
      throw .exception("cannot compute average of empty collection")
    else
      valis Hi+Lo
  }

  -- One step of compensated Welford's algorithm for mean and M2
  varianceStep:(float,(float,float,float,float,float))=>(float,float,float,float,float).
  varianceStep(X,(N,MLo,MHi,M2Lo,M2Hi)) => valof{
    (T1,E1) = two_sum(X,-MHi);
    (D1Hi,D1Lo) = two_sum(T1,E1-MLo);
    (N1,MLo1,MHi1) = meanStep(X,(N,MLo,MHi));
    (T2,E2) = two_sum(X,-MHi1);
    (D2Hi,D2Lo) = two_sum(T2,E2-MLo1);
    (M2Hi1,M2Lo1) = ddFma(M2Hi,M2Lo,D1Hi,D1Lo,D2Hi,D2Lo);
    valis (N1,MLo1,MHi1,M2Lo1,M2Hi1)
  }

  public variance:all c ~~ iter[c->>float], raises exception |= (c)=>float.
  variance(C) => valof{
    (N,_,_,M2Lo,M2Hi) = _iter(C,(0.0,0.0,0.0,0.0,0.0),varianceStep);
    if _flt_lt(N,2.0) then
      throw .exception("variance requires at least two elements")
    else {
      D = N-1.0;
      (QHi,QLo1) = two_div(M2Hi,D);
      V = QHi + (QLo1 + M2Lo/D);
      valis (_flt_lt(V,0.0) ?? 0.0 || V)
    }
  }

  public popVariance:all c ~~ iter[c->>float], raises exception |= (c)=>float.
  popVariance(C) => valof{
    (N,_,_,M2Lo,M2Hi) = _iter(C,(0.0,0.0,0.0,0.0,0.0),varianceStep);
    if _flt_eq(N,0.0) then
      throw .exception("cannot compute variance of empty collection")
    else {
      (QHi,QLo1) = two_div(M2Hi,N);
      V = QHi + (QLo1 + M2Lo/N);
      valis (_flt_lt(V,0.0) ?? 0.0 || V)
    }
  }

  public stddev:all c ~~ iter[c->>float], raises exception |= (c)=>float.
  stddev(C) => valof{
    V = variance(C);
    if ~_flt_eq(V,V) then
      valis V
    else
      valis sqrt(V)
  }

  public popStddev:all c ~~ iter[c->>float], raises exception |= (c)=>float.
  popStddev(C) => valof{
    V = popVariance(C);
    if ~_flt_eq(V,V) then
      valis V
    else
      valis sqrt(V)
  }

  -- Compute sum + error, Knuth/Moller TwoSum
  two_sum:(float,float)=>(float,float).
  two_sum(A,B) => valof{
    S = A+B;
    if ~isFinite(S) then
      valis (S,0.0)
    else {
      V = S-A;
      if ~isFinite(V) then {
        V2 = S-B;
        valis (S,(B - (S - V2)) + (A - V2))
      } else
        valis (S,(A - (S - V)) + (B - V))
    }
  }

  -- Compute product + error using FMA
  two_prod:(float,float)=>(float,float).
  two_prod(A,B) => valof{
    P = A * B;
    if ~isFinite(P) then
      valis (P,0.0)
    else
      valis (P,_flt_fma(A,B,-P))
  }

  two_div:raises exception |= (float,float) => (float,float).
  two_div(a,b) => valof{
    q = a / b;
    if ~isFinite(q) || ~isFinite(b) then
      valis (q,0.0)
    else {
      -- FMA computes (a - q * b) in one rounding step, capturing exact remainder
      rem = _flt_fma(-q, b, a);
      valis (q,rem/b)
    }
  }

  public contract all e ~~ total[e] ::= {
    total:all c ~~ iter[c->>e] |= (c) => e.
  }

  public implementation total[integer] => {
    total(S) => _iter(S,0,(+)).
  }

  -- Neumaier compensated sum step
  totalStep:(float,(float,float))=>(float,float).
  totalStep(X,(A,E)) => valof{
    (S,E1) = two_sum(A,X);
    if ~isFinite(S) then
      valis (S,0.0)
    else
      valis (S,E+E1)
  }

  public implementation total[float] => {
    total(C) => valof{
      (A,E) = _iter(C,(0.0,0.0),totalStep);
      valis (_flt_eq(E,0.0) ?? A || A + E)
    }
  }

  public minimum:all c,e ~~ comp[e], reducing[c->>e] |= (c) => e.
  minimum(S) => reduceLeft((A,B)=>(A<B??A||B),S).

  public maximum:all c,e ~~ comp[e], reducing[c->>e] |= (c) => e.
  maximum(S) => reduceLeft((A,B)=>(A>B??A||B),S).

  -- Implicit comparator required by star.heap
  leq:(float,float)=>boolean.
  leq(A,B) => A=<B.

  -- One step of two-heap online median: Lo stores -X (max-heap), Hi stores X (min-heap)
  medianStep:(float,(option[float],integer,heap[float],integer,heap[float]))=>(option[float],integer,heap[float],integer,heap[float]).
  medianStep(X,(Nan,LoSz,Lo,HiSz,Hi)) where ~_flt_eq(X,X) => (.some(X),LoSz+1,Lo,HiSz,Hi).
  medianStep(X,(.some(N),LoSz,Lo,HiSz,Hi)) => (.some(N),LoSz,Lo,HiSz,Hi).
  medianStep(X,(.none,0,Lo,0,Hi)) => (.none,1,[-X,..Lo],0,Hi).
  medianStep(X,(.none,LoSz,Lo,HiSz,Hi)) where .some(NegMax) .= findMin(Lo) => valof{
    LoMax = -NegMax;
    if LoSz == HiSz then {
      if X =< LoMax then
        valis (.none,LoSz+1,[-X,..Lo],HiSz,Hi)
      else {
        Hi1 = [X,..Hi];
        if [HMin,..Hi2] .= Hi1 then
          valis (.none,LoSz+1,[-HMin,..Lo],HiSz,Hi2)
        else
          unreachable
      }
    } else {
      if X =< LoMax then {
        Lo1 = [-X,..Lo];
        if [NegM,..Lo2] .= Lo1 then
          valis (.none,LoSz,Lo2,HiSz+1,[-NegM,..Hi])
        else
          unreachable
      } else
        valis (.none,LoSz,Lo,HiSz+1,[X,..Hi])
    }
  }

  public median:all c ~~ iter[c->>float], raises exception |= (c) => float.
  median(C) => valof{
    (NanOpt,LoSz,Lo,HiSz,Hi) = _iter(C,(.none,0,.h([]),0,.h([])),medianStep);
    if .some(Nan) .= NanOpt then
      valis Nan
    else if LoSz == 0 then
      throw .exception("median requires at least one element")
    else if .some(NegLo) .= findMin(Lo) then {
      LoMax = -NegLo;
      if LoSz > HiSz then
        valis LoMax
      else if .some(HiMin) .= findMin(Hi) then {
        if _flt_eq(LoMax,HiMin) then
          valis LoMax
        else if _flt_eq(LoMax,smallest) || _flt_eq(HiMin,largest) then
          valis (LoMax + HiMin) / 2.0
        else if _flt_lt(LoMax,0.0) == _flt_lt(HiMin,0.0) then
          valis LoMax + (HiMin - LoMax) / 2.0
        else
          valis (LoMax + HiMin) / 2.0
      } else
        unreachable
    } else
      unreachable
  }

  -- Compensated multiply-accumulate: (AccHi,AccLo) + (AHi,ALo)*(BHi,BLo)
  ddFma:(float,float,float,float,float,float)=>(float,float).
  ddFma(AccHi,AccLo,AHi,ALo,BHi,BLo) => valof{
    (P1,PE) = two_prod(AHi,BHi);
    if ~isFinite(P1) then
      valis (AccHi+P1,0.0)
    else {
      PLo = _flt_fma(AHi,BLo,_flt_fma(ALo,BHi,PE));
      (S,E) = two_sum(AccHi,P1);
      if ~isFinite(S) then
        valis (S,0.0)
      else
        valis two_sum(S,AccLo+E+PLo)
    }
  }

  -- Double-double division: (AHi,ALo) / (BHi,BLo)
  ddDiv:raises exception |= (float,float,float,float)=>(float,float).
  ddDiv(AHi,ALo,BHi,BLo) => valof{
    Q1 = AHi / BHi;
    if ~isFinite(Q1) || ~isFinite(BHi) then
      valis (Q1,0.0)
    else {
      R1 = _flt_fma(-Q1,BHi,AHi);
      (RHi,RLo) = two_sum(R1,_flt_fma(-Q1,BLo,ALo));
      valis two_sum(Q1,(RHi+RLo)/BHi)
    }
  }

  -- Compensated online float product step
  productStep:(float,(float,float))=>(float,float).
  productStep(X,(P,E)) => valof{
    P1 = P * X;
    if ~isFinite(P1) || _flt_eq(P1,0.0) then
      valis (P1,0.0)
    else {
      E1 = _flt_fma(P,X,-P1);
      valis two_sum(P1,_flt_fma(E,X,E1))
    }
  }

  public contract all e ~~ product[e] ::= {
    product:all c ~~ iter[c->>e] |= (c) => e.
  }

  public implementation product[integer] => {
    product(S) => _iter(S,1,(*)).
  }

  public implementation product[float] => {
    product(C) => valof{
      (P,E) = _iter(C,(1.0,0.0),productStep);
      valis (_flt_eq(E,0.0) ?? P || P + E)
    }
  }

  -- Online log-space geometric mean state
  geoState ::= .geoOk(float,float,float)
             | .geoZero
             | .geoInf
             | .geoNeg
             | .geoNan(float).

  geoStep:(float,geoState)=>geoState.
  geoStep(_,.geoNeg) => .geoNeg.
  geoStep(X,_) where _flt_lt(X,0.0) => .geoNeg.
  geoStep(X,_) where ~_flt_eq(X,X) => .geoNan(X).
  geoStep(_,.geoNan(N)) => .geoNan(N).
  geoStep(X,.geoInf) where _flt_eq(X,0.0) => .geoNan(_flt_minus(largest,largest)).
  geoStep(X,.geoZero) where _flt_eq(X,largest) => .geoNan(_flt_minus(largest,largest)).
  geoStep(X,.geoOk(_,_,_)) where _flt_eq(X,0.0) => .geoZero.
  geoStep(_,.geoZero) => .geoZero.
  geoStep(X,.geoOk(_,_,_)) where _flt_eq(X,largest) => .geoInf.
  geoStep(_,.geoInf) => .geoInf.
  geoStep(X,.geoOk(N,Lo,Hi)) => valof{
    (N1,Lo1,Hi1) = meanStep(_ln(X),(N,Lo,Hi));
    valis .geoOk(N1,Lo1,Hi1)
  }

  public geometricMean:all c ~~ iter[c->>float], raises exception |= (c)=>float.
  geometricMean(C) => valof{
    case _iter(C,.geoOk(0.0,0.0,0.0),geoStep) in {
      | .geoNeg do throw .exception("geometric mean requires non-negative values")
      | .geoNan(Nan) do valis Nan
      | .geoZero do valis 0.0
      | .geoInf do valis largest
      | .geoOk(N,Lo,Hi) do {
          if _flt_eq(N,0.0) then
            throw .exception("cannot compute geometric mean of empty collection")
          else
            valis (try _exp(Hi+Lo) catch { (_:errorCode) => throw .exception("geometric mean out of range") })
        }
    }
  }

  -- Compensated bivariate online state: N, Mx, My, M2x, M2y, Cxy
  bivarState ::= .bv(float,float,float,float,float,float,float,float,float,float,float).

  bivarStep:((float,float),bivarState)=>bivarState.
  bivarStep((X,Y),.bv(N,MxLo,MxHi,MyLo,MyHi,M2xLo,M2xHi,M2yLo,M2yHi,CxyLo,CxyHi)) => valof{
    (Tx1,Ex1) = two_sum(X,-MxHi);
    (Dx1Hi,Dx1Lo) = two_sum(Tx1,Ex1-MxLo);
    (N1,MxLo1,MxHi1) = meanStep(X,(N,MxLo,MxHi));
    (Tx2,Ex2) = two_sum(X,-MxHi1);
    (Dx2Hi,Dx2Lo) = two_sum(Tx2,Ex2-MxLo1);

    (Ty1,Ey1) = two_sum(Y,-MyHi);
    (Dy1Hi,Dy1Lo) = two_sum(Ty1,Ey1-MyLo);
    (_,MyLo1,MyHi1) = meanStep(Y,(N,MyLo,MyHi));
    (Ty2,Ey2) = two_sum(Y,-MyHi1);
    (Dy2Hi,Dy2Lo) = two_sum(Ty2,Ey2-MyLo1);

    (M2xHi1,M2xLo1) = ddFma(M2xHi,M2xLo,Dx1Hi,Dx1Lo,Dx2Hi,Dx2Lo);
    (M2yHi1,M2yLo1) = ddFma(M2yHi,M2yLo,Dy1Hi,Dy1Lo,Dy2Hi,Dy2Lo);
    (CxyHi1,CxyLo1) = valof{
      if ~isFinite(X) || ~isFinite(Y) || ~isFinite(MxHi1) || ~isFinite(MyHi1) then
        valis (_flt_minus(largest,largest),0.0)
      else if isFinite(Dx1Hi) && isFinite(Dy1Hi) then
        valis ddFma(CxyHi,CxyLo,Dx1Hi,Dx1Lo,Dy2Hi,Dy2Lo)
      else {
        -- Symmetric scaled fallback preserving DD precision of any non-overflowing coordinate
        try {
          if isFinite(Dy1Hi) then {
            (QxHi,QxLo) = ddScaledDiff(X,MxHi,MxLo,N1);
            (PxyHi,PxyLo) = ddFma(0.0,0.0,QxHi,QxLo,Dy1Hi,Dy1Lo);
            valis ddFma(CxyHi,CxyLo,N,0.0,PxyHi,PxyLo)
          } else if isFinite(Dx1Hi) then {
            (QyHi,QyLo) = ddScaledDiff(Y,MyHi,MyLo,N1);
            (PxyHi,PxyLo) = ddFma(0.0,0.0,Dx1Hi,Dx1Lo,QyHi,QyLo);
            valis ddFma(CxyHi,CxyLo,N,0.0,PxyHi,PxyLo)
          } else {
            Qx = X/N1 - MxHi/N1;
            Qy = Y/N1 - MyHi/N1;
            valis ddFma(CxyHi,CxyLo,N*N1,0.0,Qx*Qy,0.0)
          }
        } catch {
          (_:exception) do unreachable
        }
      }
    };

    valis .bv(N1,MxLo1,MxHi1,MyLo1,MyHi1,M2xLo1,M2xHi1,M2yLo1,M2yHi1,CxyLo1,CxyHi1)
  }

  emptyBivar:bivarState.
  emptyBivar = .bv(0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0).

  public covariance:all c ~~ iter[c->>(float,float)], raises exception |= (c)=>float.
  covariance(C) => valof{
    case _iter(C,emptyBivar,bivarStep) in {
      | .bv(N,_,_,_,_,_,_,_,_,CxyLo,CxyHi) do {
          if _flt_lt(N,2.0) then
            throw .exception("covariance requires at least two elements")
          else {
            D = N-1.0;
            (QHi,QLo1) = two_div(CxyHi,D);
            valis QHi + (QLo1 + CxyLo/D)
          }
        }
    }
  }

  public popCovariance:all c ~~ iter[c->>(float,float)], raises exception |= (c)=>float.
  popCovariance(C) => valof{
    case _iter(C,emptyBivar,bivarStep) in {
      | .bv(N,_,_,_,_,_,_,_,_,CxyLo,CxyHi) do {
          if _flt_eq(N,0.0) then
            throw .exception("cannot compute covariance of empty collection")
          else {
            (QHi,QLo1) = two_div(CxyHi,N);
            valis QHi + (QLo1 + CxyLo/N)
          }
        }
    }
  }

  public correlation:all c ~~ iter[c->>(float,float)], raises exception |= (c)=>float.
  correlation(C) => valof{
    case _iter(C,emptyBivar,bivarStep) in {
      | .bv(N,_,_,_,_,M2xLo,M2xHi,M2yLo,M2yHi,CxyLo,CxyHi) do {
          if _flt_lt(N,2.0) then
            throw .exception("correlation requires at least two elements")
          else {
            M2xRaw = M2xHi + M2xLo;
            M2yRaw = M2yHi + M2yLo;
            Cxy = CxyHi + CxyLo;
            if ~isFinite(M2xRaw) || ~isFinite(M2yRaw) || ~isFinite(Cxy) then
              valis _flt_minus(largest,largest)
            else {
              M2x = (_flt_lt(M2xRaw,0.0) ?? 0.0 || M2xRaw);
              M2y = (_flt_lt(M2yRaw,0.0) ?? 0.0 || M2yRaw);
              if _flt_eq(M2x,0.0) || _flt_eq(M2y,0.0) then
                throw .exception("correlation is undefined for constant series")
              else {
                Prod = M2x * M2y;
                R = ((_flt_lt(Prod,minNormal) || _flt_eq(Prod,largest)) ?? (Cxy / sqrt(M2x)) / sqrt(M2y) || Cxy / sqrt(Prod));
                if _flt_lt(R,-1.0) then
                  valis -1.0
                else if _flt_lt(1.0,R) then
                  valis 1.0
                else
                  valis R
              }
            }
          }
        }
    }
  }

  public linearRegression:all c ~~ iter[c->>(float,float)], raises exception |= (c)=>(float,float).
  linearRegression(C) => valof{
    case _iter(C,emptyBivar,bivarStep) in {
      | .bv(N,MxLo,MxHi,MyLo,MyHi,M2xLo,M2xHi,_,_,CxyLo,CxyHi) do {
          if _flt_lt(N,2.0) then
            throw .exception("linear regression requires at least two elements")
          else {
            M2x = M2xHi + M2xLo;
            Cxy = CxyHi + CxyLo;
            if ~isFinite(M2x) || ~isFinite(Cxy) then {
              Nan = _flt_minus(largest,largest);
              valis (Nan,Nan)
            } else if _flt_eq(M2x,0.0) then
              throw .exception("linear regression requires non-constant x values")
            else {
              (SlopeHi,SlopeLo) = ddDiv(CxyHi,CxyLo,M2xHi,M2xLo);
              (IHi,ILo) = ddFma(MyHi,MyLo,-SlopeHi,-SlopeLo,MxHi,MxLo);
              valis (SlopeHi+SlopeLo,IHi+ILo)
            }
          }
        }
    }
  }

  public forecast:all c ~~ iter[c->>(float,float)], raises exception |= (c,float)=>float.
  forecast(C,X) => valof{
    case _iter(C,emptyBivar,bivarStep) in {
      | .bv(N,MxLo,MxHi,MyLo,MyHi,M2xLo,M2xHi,_,_,CxyLo,CxyHi) do {
          if _flt_lt(N,2.0) then
            throw .exception("forecast requires at least two elements")
          else {
            M2x = M2xHi + M2xLo;
            Cxy = CxyHi + CxyLo;
            if ~isFinite(M2x) || ~isFinite(Cxy) then
              valis _flt_minus(largest,largest)
            else if _flt_eq(M2x,0.0) then
              throw .exception("forecast requires non-constant x values")
            else {
              (SlopeHi,SlopeLo) = ddDiv(CxyHi,CxyLo,M2xHi,M2xLo);
              (T1,E1) = two_sum(X,-MxHi);
              (DxHi,DxLo) = two_sum(T1,E1-MxLo);
              (YHi,YLo) = ddFma(MyHi,MyLo,SlopeHi,SlopeLo,DxHi,DxLo);
              valis YHi+YLo
            }
          }
        }
    }
  }

  -- Online higher moments state (compensated Pebay): N, MLo, MHi, M2, M3, M4
  momentsState ::= .mom(float,float,float,float,float,float).

  momentsStep:(float,momentsState)=>momentsState.
  momentsStep(X,.mom(0.0,_,_,_,_,_)) =>
    (isFinite(X) ?? .mom(1.0,0.0,X,0.0,0.0,0.0) || .mom(1.0,0.0,X,_flt_minus(X,X),_flt_minus(X,X),_flt_minus(X,X))).
  momentsStep(X,.mom(N,MLo,MHi,M2,M3,M4)) => valof{
    try{
      N1 = N+1.0;

      (T1,E1) = two_sum(X,-MHi);
      (DHi,DLo) = two_sum(T1,E1-MLo);
      (QHi,QLo1) = two_div(DHi,N1);
      QLo = QLo1 + DLo/N1;
      (SHi,E2) = two_sum(MHi,QHi);
      (MHi1,MLo1) = two_sum(SHi,MLo+E2+QLo);

      Delta = DHi + DLo;
      DeltaN = QHi + QLo;
      DeltaN2 = DeltaN * DeltaN;
      Term1 = Delta * DeltaN * N;
      M4_1 = M4 + (N1 * N1 - 3.0 * N1 + 3.0) * DeltaN2 * Term1 + 6.0 * DeltaN2 * M2 - 4.0 * DeltaN * M3;
      M3_1 = M3 + (N1 - 2.0) * DeltaN * Term1 - 3.0 * DeltaN * M2;
      M2_1 = M2 + Term1;

      valis .mom(N1,MLo1,MHi1,M2_1,M3_1,M4_1)
    } catch {
      (_:exception) do unreachable
    }
  }

  emptyMoments:momentsState.
  emptyMoments = .mom(0.0,0.0,0.0,0.0,0.0,0.0).

  public popSkewness:all c ~~ iter[c->>float], raises exception |= (c)=>float.
  popSkewness(C) => valof{
    case _iter(C,emptyMoments,momentsStep) in {
      | .mom(N,_,_,M2,M3,_) do {
          if _flt_lt(N,2.0) then
            throw .exception("population skewness requires at least two elements")
          else if ~isFinite(M2) || ~isFinite(M3) then
            valis _flt_minus(largest,largest)
          else if _flt_eq(M2,0.0) then
            throw .exception("skewness is undefined for constant series")
          else
            valis (M3 / M2) * (sqrt(N) / sqrt(M2))
        }
    }
  }

  public skewness:all c ~~ iter[c->>float], raises exception |= (c)=>float.
  skewness(C) => valof{
    case _iter(C,emptyMoments,momentsStep) in {
      | .mom(N,_,_,M2,M3,_) do {
          if _flt_lt(N,3.0) then
            throw .exception("skewness requires at least three elements")
          else if ~isFinite(M2) || ~isFinite(M3) then
            valis _flt_minus(largest,largest)
          else if _flt_eq(M2,0.0) then
            throw .exception("skewness is undefined for constant series")
          else {
            G1 = (M3 / M2) * (sqrt(N) / sqrt(M2));
            valis (sqrt(N * (N - 1.0)) / (N - 2.0)) * G1
          }
        }
    }
  }

  public popKurtosis:all c ~~ iter[c->>float], raises exception |= (c)=>float.
  popKurtosis(C) => valof{
    case _iter(C,emptyMoments,momentsStep) in {
      | .mom(N,_,_,M2,_,M4) do {
          if _flt_lt(N,2.0) then
            throw .exception("population kurtosis requires at least two elements")
          else if ~isFinite(M2) || ~isFinite(M4) then
            valis _flt_minus(largest,largest)
          else if _flt_eq(M2,0.0) then
            throw .exception("kurtosis is undefined for constant series")
          else
            valis ((N * (M4 / M2)) / M2) - 3.0
        }
    }
  }

  public kurtosis:all c ~~ iter[c->>float], raises exception |= (c)=>float.
  kurtosis(C) => valof{
    case _iter(C,emptyMoments,momentsStep) in {
      | .mom(N,_,_,M2,_,M4) do {
          if _flt_lt(N,4.0) then
            throw .exception("kurtosis requires at least four elements")
          else if ~isFinite(M2) || ~isFinite(M4) then
            valis _flt_minus(largest,largest)
          else if _flt_eq(M2,0.0) then
            throw .exception("kurtosis is undefined for constant series")
          else {
            G2 = ((N * (M4 / M2)) / M2) - 3.0;
            valis ((N - 1.0) / ((N - 2.0) * (N - 3.0))) * ((N + 1.0) * G2 + 6.0)
          }
        }
    }
  }
}
