test.eras{
  import star.
  import star.assert.
  import star.mbox.

  -- Sieve of Erastosthnese

  implementation all t ~~ filter[cons[t]->>t] => let{.
    filter(L,F) => case L in {
      | [] => []
      | [E,..Es] where F(E) => [E,..filter(Es,F)]
      | [_,..Es] => filter(Es,F)
    }
  .} in {
    (LL ^/ F) => filter(LL,F)
  }

  divides(X,Y) => (try X%Y==0 catch {(_:exception) => unreachable}).

  sieve:(integer) => cons[integer].
  sieve(Bound) => let{.
    filter(Candidates,P) => Candidates^/nonMultiple(P).

    nonMultiple(P) => (X)=>~divides(X,P).

    primes:(cons[integer])=>cons[integer].
    primes([]) => [].
    primes([P,..Rest]) => [P,..primes(filter(Rest,P))].
  .} in primes(iota(2,Bound)).


  -- Sieve of Erastosthenes, using generators

  genOdds = generator{
    Ix := 1;
    while .true do{
      Ix := Ix!+2;
      yield Ix!
    }
  }

  primeFilter:(integer,generator[integer])=>generator[integer].
  primeFilter(Prm,Gen) => generator{
    for Nxt : Gen do{
      if ~divides(Prm,Nxt) then
	yield Nxt
    }
  }

  primeSieve:(integer,generator[integer]) => integer.
  primeSieve(Limit,Gen) => valof{
    case Gen resume ._next in {
      | ._yld(Nxt) do {
	if Nxt < Limit then
	  valis primeSieve(Limit,primeFilter(Nxt,Gen))
	else
	valis Nxt
      }
    }
  }.

  main:(){}.
  main(){
    show sieve(1000);
    Prime = primeSieve(1000,genOdds);
    show "first prime greater than 1000 is $(Prime)"
  }
}
