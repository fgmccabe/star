test.as2{
  import star.
  import star.assert.

  checkLists() => let{.
    foo : ref integer.
    foo = ref 0.

    clearFoo:()=>boolean.
    clearFoo() => valof{
      foo := 0;
      valis .false
    }

    mark:(integer)=>boolean.
    mark(X) => valof{
      foo := X;
      valis .true
    }
  .} in let{.
    check:(cons[integer],cons[integer])=>boolean.
    check([],[]) => .true.
    check([E,..Es],[D,..Ds]) =>
      ( try D==E ??
	  mark(D) && check(Es,Ds) ||
	  clearFoo()
	catch {
	.() => .false
	}
      ).
    check(_,_) default => clearFoo().
  .} in check.

  notMuch:()=>() throws ().
  notMuch()=>valof{
    showMsg("hello there");
    throw ()
  }

  main:(){}.
  main(){
    try{
      assert checkLists()([1,2],[1,2]);
      assert ~checkLists()([],[1]);
      show notMuch();
    } catch {
      .() do showMsg("as expected")
    }
  }
}
