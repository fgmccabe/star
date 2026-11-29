test.ce{
  import star.
  import star.assert.

  contract all x,y ~~ corc[x,y] ::= {
    coer:(x)=>y
  }

  implementation raises exception |= corc[string,integer] => {
    coer(Txt) => (try
      _str2int(Txt)
      catch
      { (_:errorCode) =>
	  throw .exception("Cannot parse #(Txt) as integer")}).
  }

  implementation raises exception |= corc[string,float] => {
    coer(Txt) => (try
      _str2flt(Txt) catch
      { (_:errorCode) =>
	  throw .exception("Cannot parse #(Txt) as float")}).
  }

  implementation raises exception |= corc[char,integer] => {
    coer(Ch) => throw .exception(""). -- _codePoint(Ch)
  }

  main:(){}
  main(){
    try{
      show (coer(`$`):integer);
      assert (coer("23"):integer)==23;
      show (coer("2.3"):float);
      show (coer("alpha"):integer);
    } catch {
      (M:exception) do { show "exception $(M)" }
    };

    try{
      show (coer("2.3x"):float);
    } catch {
      (M:exception) do { show "exception $(M)" }
    }
  }
}
