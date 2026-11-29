test.do14{
  -- Test throws
  import star.
  import star.assert.

  isEven: (integer) => boolean throws string.
  isEven(X) where (try X%2==0 catch {(_:exception) => .false}) => .true.
  isEven(X) default => throw "$(X) not even".

  main:(){}.
  main(){
    try{
      assert isEven(2);
      assert ~ isEven(3);
    } catch {
      M do showMsg("We got #(M)")
    }
  }
}
