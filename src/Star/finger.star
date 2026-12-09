star.finger{
  import star.core.
  import star.collection.
  import star.cons.
  import star.arith.
  import star.coerce.
  import star.monad.
  import star.iterable.
  import star.strings.
  import star.option.

  -- 2-3 finger trees.

  public fingerTree[a] ::=
    .eTree |
    .single(a) |
    .deep(integer,digit[a],fingerTree[node[a]],digit[a]).

  digit[a] ::= .one(a) | .two(a,a) | .three(a,a,a) | .four(a,a,a,a).

  node[a] ::= .node2(integer,a,a) | .node3(integer,a,a,a).

  contract all t,e ~~ reduction[t->>e] ::= {
    reducer:all a ~~ ((e,a)=>a) => (t,a) => a.
    reducel:all a ~~ ((e,a)=>a) => (t,a) => a.
  }

  implementation all e ~~ reduction[cons[e]->>e] => {
    reducer(F) => (L,U) => foldRight(F,U,L).
    reducel(F) => (L,U) => foldLeft(F,U,L).
  }

  implementation all e ~~ reduction[node[e]->>e] => {
    reducer = reducerNode.
    reducel = reducelNode.
  }

  reducerNode:all e,a ~~ ((e,a)=>a) => (node[e],a)=>a.
  reducerNode(F) => let{
    rdr(.node2(_,a,b),z) => F(a,F(b,z)).
    rdr(.node3(_,a,b,c),z) => F(a,F(b,F(c,z))).
  } in rdr.

  reducelNode:all e,a ~~ ((e,a)=>a) => (node[e],a)=>a.
  reducelNode(F) => let{
    rdl(.node2(_,b,a),z) => F(a,F(b,z)).
    rdl(.node3(_,c,b,a),z) => F(a,F(b,F(c,z))).
  } in rdl.

  implementation all e ~~ reduction[digit[e]->>e] => {
    reducer = reducerDigits.
    reducel = reducelDigits.
  }

  reducerDigits:all e,a ~~ ((e,a)=>a) => (digit[e],a)=>a.
  reducerDigits(F) => let{
    rdr(.one(x),z) => F(x,z).
    rdr(.two(u,v),z) => F(u,F(v,z)).
    rdr(.three(u,v,w),z) => F(u,F(v,F(w,z))).
    rdr(.four(u,v,w,x),z) => F(u,F(v,F(w,F(x,z)))).
  } in rdr.

  reducelDigits:all e,a ~~ ((e,a)=>a) => (digit[e],a)=>a.
  reducelDigits(F) => let{
    rdl(.one(u),z) => F(u,z).
    rdl(.two(u,v),z) => F(v,F(u,z)).
    rdl(.three(u,v,w),z) => F(w,F(v,F(u,z))).
    rdl(.four(u,v,w,x),z) => F(w,F(v,F(u,F(x,z)))).
  } in rdl.

  implementation all e ~~ coercion[digit[e],cons[e]] => {
    _coerce(.one(x)) => [x].
    _coerce(.two(x,y)) => [x,y].
    _coerce(.three(x,y,z)) => [x,y,z].
    _coerce(.four(x,y,z,u)) => [x,y,z,u].
  }

  implementation all e ~~ coercion[node[e],cons[e]] => {
    _coerce(.node2(_,l,r)) => [l,r].
    _coerce(.node3(_,l,m,r)) => [l,m,r].
  }

  implementation all e ~~ reduction[fingerTree[e]->>e] => {
    reducer = reducerTree.
    reducel = reducelTree.
  }

  reducerTree:all a,e ~~ ((e,a)=>a) => ((fingerTree[e],a)=>a).
  reducerTree(F) => let{.
    rdr(.eTree,z) => z.
    rdr(.single(u),z) => F(u,z).
    rdr(.deep(_,lft,mid,rgt),z) => let{
      F1 = reducerDigits(F).
      F2 = reducerTree(reducerNode(F)).
    } in F1(lft,F2(mid,F1(rgt,z)))
 .} in rdr.

  reducelTree:all e,a ~~ ((e,a)=>a) => (fingerTree[e],a)=>a.
  reducelTree(F) => let{.
    rdl(.eTree,z) => z.
    rdl(.single(u),z) => F(u,z).
    rdl(.deep(_,lft,mid,rgt),z) => let{
      F1 = reducelDigits(F).
      F2 = reducelTree(reducelNode(F)).
    } in F1(rgt,F2(mid,F1(lft,z))).
 .} in rdl.

  implementation all e ~~ concat[digit[e]] => {
  -- Partial, full implementation not possible.
    .one(a)++.one(b) => .two(a,b).
    .one(a)++.two(b,c) => .three(a,b,c).
    .one(a)++.three(b,c,d) => .four(a,b,c,d).
    .two(a,b)++.one(c) => .three(a,b,c).
    .two(a,b)++.two(c,d) => .four(a,b,c,d).
    .three(a,b,c)++.one(d) => .four(a,b,c,d).
    _multicat(.cons(T,.nil)) => T.
    _multicat(.cons(T,Ts)) => T++_multicat(Ts).
  }

  implementation all e ~~ head[digit[e]->>e] => {
    head(.one(x)) => .some(x).
    head(.two(x,_)) => .some(x).
    head(.three(x,_,_)) => .some(x).
    head(.four(x,_,_,_)) => .some(x).

    tail(.one(_)) => .none.
    tail(.two(_,x)) => .some(.one(x)).
    tail(.three(_,y,z)) => .some(.two(y,z)).
    tail(.four(_,x,y,z)) => .some(.three(x,y,z)).
  }

  prepend:all e ~~ measure[e->>integer] |= (e,fingerTree[e]) => fingerTree[e].
  prepend(a,.eTree) => .single(a).
  prepend(a,.single(b)) => .deep(size(a)⊕size(b),.one(a),.eTree,.one(b)).
  prepend(a,.deep(M,.four(x,y,z,u),mid,r)) =>
    .deep(size(a)⊕M,.two(a,x),prepend(.node3(size(y)⊕size(z)⊕size(u),y,z,u),mid),r).
  prepend(a,.deep(M,l,mid,r)) => .deep(size(a)⊕M,.one(a)++l,mid,r).

  append:all e ~~ measure[e->>integer] |=
    (e,fingerTree[e]) => fingerTree[e].
  append(x,.eTree) => .single(x).
  append(x,.single(a)) => .deep(size(x)⊕size(a),.one(a),.eTree,.one(x)).
  append(x,.deep(M,l,mid,.four(a,b,c,d))) =>
    .deep(size(x)⊕M,l,append(.node3(size(a)⊕size(b)⊕size(c),a,b,c),mid),.two(d,x)).
  append(x,.deep(M,l,mid,r)) => .deep(size(x)⊕M,l,mid,r++.one(x)).

  liftPrepend:all e,f ~~ reduction[f->>e],measure[e->>integer] |=
    (f,fingerTree[e]) => fingerTree[e].
  liftPrepend = reducer(prepend).

  liftAppend:all e,f ~~ reduction[f->>e],measure[e->>integer] |=
    (f,fingerTree[e])=>fingerTree[e].
  liftAppend = reducel(append).

  app3:all a ~~ measure[a->>integer] |=
    (fingerTree[a],cons[a],fingerTree[a]) => fingerTree[a].
  app3(.eTree,ts,xs) => liftPrepend(ts,xs).
  app3(xs,ts,.eTree) => liftAppend(ts,xs).
  app3(.single(x),ts,xs) => prepend(x,liftPrepend(ts,xs)).
  app3(xs,ts,.single(x)) => append(x,liftAppend(ts,xs)).
  app3(.deep(M1,pr1,m1,sf1),ts,.deep(M2,pr2,m2,sf2)) =>
    .deep(M1⊕M2,pr1,app3(m1,nodes(sf1::cons[a]++ts++pr2::cons[a]),m2),sf2).

  nodes:all e ~~ measure[e->>integer] |= (cons[e]) => cons[node[e]].
  nodes([a,b]) => [.node2(size(a)⊕size(b),a,b)].
  nodes([a,b,c]) => [.node3(size(a)⊕size(b)⊕size(c),a,b,c)].
  nodes([a,b,c,d]) => [.node2(size(a)⊕size(b),a,b),.node2(size(c)⊕size(d),c,d)].
  nodes([a,b,c,..l]) => [.node3(size(a)⊕size(b)⊕size(c),a,b,c),..nodes(l)].

  public implementation all e ~~ measure[e->>integer] |=
    concat[fingerTree[e]] => {
      T1++T2 => app3(T1,[],T2).
      _multicat(.nil) => .eTree.
      _multicat(.cons(T,Ts)) => T++_multicat(Ts).
    }.

  public implementation all e ~~ measure[e->>integer] |=
    sequence[fingerTree[e]->>e] => {
      _cons(e,t) => prepend(e,t).
      _nil = .eTree.
    }.

  -- Implement measure contract
  implementation all a ~~ measure[node[a]->>integer] => {
    size(.node2(V,_,_)) => V.
    size(.node3(V,_,_,_)) => V.
    isEmpty(_) => .false.
  }.

  implementation all a ~~ measure[a->>integer] |=
    measure[digit[a]->>integer] => {
      size(.one(A)) => size(A).
      size(.two(A,B)) => size(A)⊕size(B).
      size(.three(A,B,C)) => size(A)⊕size(B)⊕size(C).
      size(.four(A,B,C,D)) => size(A)⊕size(B)⊕size(C)⊕size(D).
      isEmpty(_) => .false.
    }.

  public implementation all a ~~ measure[a->>integer] |=
    measure[fingerTree[a]->>integer] => {
      size(.eTree) => zed.
      size(.single(A)) => size(A).
      size(.deep(V,_,_,_)) => V.
      isEmpty(.eTree) => .true.
      isEmpty(_) default => .false.
    }.

  -- Implement iter contract

  public implementation all t ~~ measure[t->>integer] |=
    iter[fingerTree[t]->>t] => {.
      _iter:all x ~~ (fingerTree[t],x,(t,x)=>x) => x.
      _iter(Lst,St,Fn) => iterOverFinger(Lst,St,Fn).

      private iterOverFinger:all x ~~ (fingerTree[t],x,(t,x)=>x) => x.
      iterOverFinger(.eTree,St,_) => St.
      iterOverFinger(Tr,St,Fn) where 
	  .consl(El,tl) .= viewl(Tr) => iterOverFinger(tl,Fn(El,St),Fn).
    .}.

  public implementation all t ~~ measure[t->>integer] |= generate[fingerTree[t]->>t] => {
    _generate(T) => iterGenerator(T)
  }

  private iterOverFinger:all t ~~ measure[t->>integer] |= (fingerTree[t],(t){}){}.
  iterOverFinger(.eTree,_) do {}.
  iterOverFinger(Tr,Fn) where .consl(El,tl) .= viewl(Tr) do {
    Fn(El);
    iterOverFinger(tl,Fn)
  }

  public implementation all t ~~ measure[t->>integer] |=
    iterate[fingerTree[t]->>t] => {
      _iterate(Lst,Fn) do iterOverFinger(Lst,Fn)
    }

  -- Implement display

  all s/1,a ~~ viewL[s,a] ::= .nill | .consl(a,s[a]).

  viewl:all e ~~ measure[e->>integer] |= (fingerTree[e])=>viewL[fingerTree,e].
  viewl(.eTree) => .nill.
  viewl(.single(E)) => .consl(E,.eTree).
  viewl(.deep(M,Lft,Md,Rgt)) where H?=head(Lft) =>
    .consl(H,deepL(tail(Lft),Md,Rgt)).

  toDigit:all e ~~ (node[e])=>digit[e].
  toDigit(.node2(_,x,y)) => .two(x,y).
  toDigit(.node3(_,x,y,z)) => .three(x,y,z).

  toTree:all e ~~ measure[e->>integer] |= (digit[e]) => fingerTree[e].
  toTree(.one(x)) => .single(x).
  toTree(.two(x,y)) => .deep(size(x)⊕size(y),.one(x),.eTree,.one(y)).
  toTree(.three(x,y,z)) => .deep(size(x)⊕size(y)⊕size(z),.two(x,y),.eTree,.one(z)).
  toTree(.four(x,y,z,u)) => .deep(size(x)⊕size(y)⊕size(z)⊕size(u),.two(x,y),.eTree,.two(z,u)).

  deepL:all e ~~ measure[e->>integer] |=
    (option[digit[e]],fingerTree[node[e]],digit[e]) => fingerTree[e].
  deepL(.none,Md,Rgt) =>
    ( .consl(H,M) .= viewl(Md) ??
	.deep(size(H)⊕size(M)⊕size(Rgt),toDigit(H),M,Rgt) ||
	toTree(Rgt)).
  deepL(.some(L),Md,Rgt) => .deep(size(L)⊕size(Md)⊕size(Rgt),L,Md,Rgt).

  public implementation all e ~~ measure[e->>integer] |=
    head[fingerTree[e]->>e] => {
      head(T) where .consl(h,_) .= viewl(T) => .some(h).
      head(_) => .none.

      tail(T) where .consl(_,t) .= viewl(T) => .some(t).
      tail(_) => .none.
    }.

  all s/1,a ~~ viewR[s,a] ::= .nilr | .consr(a,s[a]).

  viewr:all e ~~ measure[e->>integer] |= (fingerTree[e])=>viewR[fingerTree,e].
  viewr(.eTree) => .nilr.
  viewr(.single(E)) => .consr(E,.eTree).
  viewr(.deep(M,Lft,Md,Rgt)) where L?=last(Rgt) => .consr(L,deepR(lead(Rgt),Md,Lft)).

  deepR:all e ~~ measure[e->>integer] |=
    (option[digit[e]],fingerTree[node[e]],digit[e]) => fingerTree[e].
  deepR(.none,Md,Lft) =>
    ( .consr(L,F) .= viewr(Md) ??
	.deep(size(Lft)⊕size(F)⊕size(L),Lft,F,toDigit(L)) ||
	toTree(Lft)).
  deepR(.some(L),Md,Rgt) => .deep(size(L)⊕size(Md)⊕size(Rgt),L,Md,Rgt).

  implementation all e ~~ back[digit[e]->>e] => {
    last(.one(x)) => .some(x).
    last(.two(_,x)) => .some(x).
    last(.three(_,_,x)) => .some(x).
    last(.four(_,_,_,x)) => .some(x).

    lead(.one(_)) => .none.
    lead(.two(x,_)) => .some(.one(x)).
    lead(.three(x,y,_)) => .some(.two(x,y)).
    lead(.four(x,y,z,_)) => .some(.three(x,y,z)).
  }

  public implementation all e ~~ measure[e->>integer] |= back[fingerTree[e]->>e] => {
    last(T) where .consr(l,_) .= viewr(T) => .some(l).
    last(_) => .none.

    lead(T) where .consr(_,f) .= viewr(T) => .some(f).
    lead(_) => .none.
  }

  public implementation all e ~~ measure[e->>integer] |= stream[fingerTree[e]->>e] => {
    _eof(.eTree) => .true.
    _eof(_) => .false.

    _hdtl(T) where .consl(h,t) .= viewl(T) => .some((h,t)).
    _hdtl(_) => .none.
  }

  public implementation all e ~~ display[e] |= display[fingerTree[e]] => {
    disp(T) => "[#(interleave(dispTree(T,(x,L)=>.cons(disp(x),L),.nil),", ")*)]".
  }

  dispTree:all e ~~ (fingerTree[e],(e,cons[string])=>cons[string],cons[string]) => cons[string].
  dispTree(.eTree,_,L) => L.
  dispTree(.single(x),d,L) => d(x,L).
  dispTree(.deep(_,Lft,Md,Rgt),d,L) =>
    dispDigits(Lft,d,
      dispTree(Md,(N,LL)=>dispNode(N,d,LL),
	dispDigits(Rgt,d,L))).

  dispDigits:all e ~~ (digit[e],(e,cons[string])=>cons[string],cons[string]) => cons[string].
  dispDigits(.one(x),d,L) => d(x,L).
  dispDigits(.two(x,y),d,L) => d(x,d(y,L)).
  dispDigits(.three(x,y,z),d,L) =>
    d(x,d(y,d(z,L))).
  dispDigits(.four(x,y,z,u),d,L) =>
    d(x,
      d(y,
	d(z,
	  d(u,L)))).

  dispNode:all e ~~ (node[e],(e,cons[string])=>cons[string],cons[string]) => cons[string].
  dispNode(.node2(_,x,y),d,L) => d(x,d(y,L)).
  dispNode(.node3(_,x,y,z),d,L) =>
    d(x,d(y,d(z,L))).

}
