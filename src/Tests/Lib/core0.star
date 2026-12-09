star.core0{
  -- special core to use in emergency
  public boolean ::= .true | .false.

  public contract all a,b ~~ measure[a->>b] ::= {
    size:(a) => b.
    isEmpty:(a) => boolean.
  }

  
}
