///|
test "illegal separators and unterminated reb are formatted verbatim" {
  for separator in ["\r", "\u2028", "\u2029"] {
    for
      content in [
        "// 😀" + separator + "keep\nfn  after(){}",
        "/// 😀" + separator + "keep\nfn  after(){}",
        "#attr.name(😀" + separator + ")\nfn  after(){}",
        "let x = #|😀" + separator + "keep\nfn  after(){}",
        "let x = $|😀" + separator + "keep\nfn  after(){}",
        "let x = \"😀\\{1" + separator + "+2}\"\nfn  after(){}",
        "let x = \"😀\\{reb\"x" + separator + "y\"}\"\nfn  after(){}",
      ] {
      assert_eq(format(content, block_line=false), content)
    }
    for prefix in ["\"", "b\"", "re\"", "reb\"", "'", "b'"] {
      let source = "let  x=" +
        prefix +
        separator +
        prefix[prefix.length() - 1:].to_owned() +
        "\nfn  after(){}"
      assert_eq(format(source, block_line=false), source)
    }
  }
  for newline in ["\n", "\r\n"] {
    let source = "let  x=reb\"😀" + newline + "fn  after(){}"
    assert_eq(format(source, block_line=false), source)
  }
}
