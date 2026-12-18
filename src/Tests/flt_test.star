test.flt_test {
  import star.
  import star.assert.

  public test_div:(){}.
  test_div() {
    try {
      val = 15044000.0 / 1.0e6;
      showMsg("15044000.0 / 1.0e6 = $(val)");
    } catch {
      .exception(M) do showMsg("div exception: $(M)")
    }
  }

  public test_coercion:(){}.
  test_coercion() {
    try {
      fVal = 15044000::float;
      showMsg("15044000::float = $(fVal)");

      showMsg("trunc(15.044) = $(trunc(15.044))");

      truncVal = trunc(15.044)::integer;
      showMsg("trunc(15.044)::integer = $(truncVal)");
    } catch {
      .exception(M) do showMsg("coercion exception: $(M)")
    }
  }

  public test_arith:(){}.
  test_arith() {
    try {
      showMsg("1.5 + 2.5 = $(1.5 + 2.5)");
      showMsg("5.5 - 1.5 = $(5.5 - 1.5)");
      showMsg("2.0 * 3.0 = $(2.0 * 3.0)");
      showMsg("7.0 / 2.0 = $(7.0 / 2.0)");
      showMsg("7.0 % 2.0 = $(7.0 % 2.0)");
    } catch {
      .exception(M) do showMsg("arith exception: $(M)")
    }
  }

  public test_literals_and_roundtrip:(){}.
  test_literals_and_roundtrip() {
    try {
      -- Exact literal lexing and .co round-trip
      assert _flt_eq(99.5, 199.0 / 2.0);
      assert _flt_eq(0.3, 3.0 / 10.0);
      assert _flt_eq(1.0E+5, 100000.0);
      assert _flt_eq(1.0e+5, 100000.0);
      assert _flt_eq(1.0E-5, 1.0 / 100000.0);
      assert _flt_eq(0.1e309, 1.0e308);
      assert _flt_eq(10000000000000000000.0, 1.0e19);
      assert _flt_eq(5.0e-324, "5e-324"::float);
      assert _flt_eq(2.2250738585072014e-308, "2.2250738585072014e-308"::float);
      assert _flt_eq(1.7976931348623157e308, "1.7976931348623157e308"::float);
      assert ~_flt_eq(5.0e-324, 0.0);

      -- Pure-Star decimalToFloat exactness (Clinger, bigint, halfway ties, subnormals)
      assert _flt_eq(decimalToFloat(0b995, -1), 99.5);
      assert _flt_eq(decimalToFloat(0b3, -1), 0.3);
      assert _flt_eq(decimalToFloat(0b5, -324), 5.0e-324);
      assert _flt_eq(decimalToFloat(0b24703282292062327, -340), 0.0);
      assert _flt_eq(decimalToFloat(0b24703282292062328, -340), 5.0e-324);
      assert _flt_eq(decimalToFloat(0b90071992547409925, -1), 9007199254740992.0);
      assert _flt_eq(decimalToFloat(0b90071992547409935, -1), 9007199254740994.0);
      assert _flt_eq(decimalToFloat(0b314159265358979323846, -20), 3.141592653589793);
      assert _flt_eq(decimalToFloat(0b5, -300), "5e-300"::float);
      assert _flt_eq(decimalToFloat(0b5, -310), "5e-310"::float);
      assert _flt_eq(decimalToFloat(0b17976931348623157, 292), 1.7976931348623157e308);
      -- Negative mantissa, zero, overflow, underflow (including -0.0 preservation)
      assert _flt_eq(decimalToFloat(0b0, 100), 0.0);
      assert _flt_eq(decimalToFloat(-0b995, -1), -99.5);
      assert _flt_eq(decimalToFloat(-0b995, 30), "-995e30"::float);
      assert _flt_eq(decimalToFloat(-0b9223372036854775808, 0), -9223372036854775808.0);
      assert _float_bits(decimalToFloat(-0b1, -400)) == (-9223372036854775807 - 1);
      assert _flt_eq(decimalToFloat(0b1, 400), 1.0e400);

      -- Shortest round-trip float <-> string and bounded precision formatting
      assert (99.5::string) == "99.5";
      assert (0.1::string) == "0.1";
      assert (3.141592653589793::string) == "3.141592653589793";
      assert (5.0e-324::string) == "5.0E-324";
      assert (1.7976931348623157e308::string) == "1.7976931348623157E308";
      assert _flt2str(1.23e20, -1, `g`, .false) == "1.23E20";
      assert _flt2str(1.23e10, -1, `g`, .false) == "12300000000.0";
      assert size(_flt2str(1.0, 2000, `s`, .false)) > 0;
      assert size(_flt2str(5.0e-324, 0, `f`, .false)) > 300;
      assert _format(3.5, "9.99") == "3.50";
      Third = 1.0 / 3.0;
      assert _flt_eq((Third::string)::float, Third);
      Seventh = 1.0 / 7.0;
      assert _flt_eq((Seventh::string)::float, Seventh);
    } catch {
      (E:exception) do {
        showMsg("unexpected exception: $(E)");
        assert .false
      }
    }
  }

  main:(){}.
  main() {
    showMsg("Package: #(__pkg__)");
    test_div();
    test_coercion();
    test_arith();
    test_literals_and_roundtrip();
  }

  public _main:(cons[string]) => integer.
  _main([]) => valof { main(); valis 0 }
}
