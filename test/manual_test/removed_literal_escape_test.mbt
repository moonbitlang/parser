///|
test "removed literal escapes reject all source parsers before lowering" {
  for
    literal in [
      "'\\x41'", "'\\o101'", "\"\\x41\"", "\"\\o101\"", "\"\\uD83D\\uDE00\"", "b\"\\u0041\"",
      "b\"\\u{41}\"", "b\"\\uD83D\\uDE00\"", "\"\\{ \"\\x41\" }\"", "\"\\{ b\"\\u0041\" }\"",
    ] {
    for newline in ["\n", "\r\n"] {
      let source = "// 😀" +
        newline +
        "let bad = " +
        literal +
        newline +
        "fn after() { 42 }"
      let (hand, hand_reports) = @parser.parse_string(
        source,
        name="literal.mbt",
        parser=Handrolled,
      )
      let (_, yacc_reports) = @parser.parse_string(
        source,
        name="literal.mbt",
        parser=MoonYacc,
      )
      assert_eq(hand_reports.length(), 1, msg=source)
      assert_eq(yacc_reports.length(), 1, msg=source)
      assert_eq(hand_reports[0].loc, yacc_reports[0].loc)
      assert_true(
        hand.last()
        is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
        msg=source,
      )
      let cst = @untyped_cst.parse_structure(source, name="literal.mbt")
      assert_eq(cst.diagnostics_view().length(), 1, msg=source)
      assert_eq(cst.diagnostics_view()[0].loc, hand_reports[0].loc)
      assert_eq(cst.root().source_span, (0, source.length()))
      let (impls, reports) = cst.to_impls()
      assert_true(impls.is_empty())
      assert_eq(reports.length(), 1)
      assert_eq(@fmt.format(source, block_line=false), source)
    }
  }
}

///|
test "modern literal replacements keep all source parser ASTs equivalent" {
  for
    source in [
      "let c = '\\u0041'", "let c = '\\u{41}'", "let s = \"\\u0041\\u{1f600}\"",
      "let b = b'\\x41'", "let b = b'\\o101'", "let b = b\"\\x41\\o101\"", "let s = \"\\\\x41\\\\o101\"",
      "let s = b\"\\\\u0041\"", "let regex = re\"\\x41\\o101\"", "let regex = reb\"\\x41\"",
      "let s = \"\\{ b\"\\x41\" }\"", "let s = (\n#|\\x41 \\uD83D\\uDE00\n)",
    ] {
    expect_accepted(source, "modern_literal.mbt")
    @basic.show_loc.protect(String, () => {
      expect_accepted(source, "modern_literal.mbt")
    })
  }
}

///|
test "mbtx literal diagnostics preserve frontmatter offsets" {
  for newline in ["\n", "\r\n"] {
    let header = "---" +
      newline +
      "// 😀" +
      newline +
      "experimental = true" +
      newline +
      "---" +
      newline
    let source = header +
      "let bad = \"😀\\x41\"" +
      newline +
      "fn after() { 42 }"
    let (_, hand_reports) = @parser.parse_mbtx_string(
      source,
      name="literal.mbtx",
      parser=Handrolled,
    )
    let (_, yacc_reports) = @parser.parse_mbtx_string(
      source,
      name="literal.mbtx",
      parser=MoonYacc,
    )
    let cst = @untyped_cst.parse_mbtx(source, name="literal.mbtx")
    assert_eq(hand_reports.length(), 1)
    assert_eq(yacc_reports.length(), 1)
    assert_eq(cst.diagnostics.length(), 1)
    assert_eq(hand_reports[0].loc.start.fname, "literal.mbtx")
    assert_eq(hand_reports[0].loc.start.lnum, 5)
    assert_eq(hand_reports[0].loc, yacc_reports[0].loc)
    assert_eq(hand_reports[0].loc, cst.diagnostics[0].loc)
    assert_true(cst.body.to_impls().0.is_empty())
  }
}
