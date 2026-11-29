test.iostrm{
  import star.
  import star.io.
  import star.iostream.
  import star.assert.

  countCPs:(string)=>integer throws ioException.
  countCPs(Fl) => let{.
   count([],Cx) => Cx.
   count([_,..Rst],Cx) => count(Rst,Cx+1)
  .} in count(inCharStream(Fl),0).

  _main:(cons[string]) => integer.
  _main([Fl,.._]) => main(Fl).
  _main([]) => main("iocopy.star").

  main:(string)=>integer.
  main(Fl) => valof{
    try{
      Strm = inCharStream(Fl);

      showMsg("unforced stream: $(Strm)");
      Forced = forceStream(Strm);

      showMsg("forced stream: #(_implode(Forced))");

      showMsg("forced line stream $(forceStream(inLineStream(Fl)))");

      showMsg("Char count $(foldLeft((_,Ix)=>Ix+1,0,inCharStream(Fl)))");

      assert countCPs(Fl)==foldLeft((_,Ix)=>Ix+1,0,inCharStream(Fl));

    } catch {
      | (Cde:ioException) do showMsg("error code $(Cde)")
    };
    valis 0
  }
}
  
      
      

