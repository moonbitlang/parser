///|
test "legacy literal escapes preserve ASTs and locations across source parsers" {
  for
    literal in [
      "'\\x41'", "'\\o101'", "\"\\x41\"", "\"\\o101\"", "\"\\uD83D\\uDE00\"", "b\"\\u0041\"",
      "b\"\\u{41}\"", "b\"\\uD83D\\uDE00\"", "\"\\{ \"\\x41\" }\"", "\"\\{ b\"\\u0041\" }\"",
    ] {
    for newline in ["\n", "\r\n"] {
      let source = "// 😀" +
        newline +
        "let s = " +
        literal +
        newline +
        "fn after() { 42 }"
      @basic.show_loc.protect(Json, () => expect_accepted(source, "literal.mbt"))
      let formatted = @fmt.format(source, block_line=false)
      assert_eq(@fmt.format(formatted, block_line=false), formatted)
      assert_eq(cst_impls_json(formatted, ""), cst_impls_json(source, ""))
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
