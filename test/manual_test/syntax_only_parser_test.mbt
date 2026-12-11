///|
test "file entry points parse declarations without contextual validation" {
  for
    source in [
      "declare let value : Int = 1", "declare const VALUE : Int = 1", "declare struct S {}",
      "declare type T = Int", "declare trait T {}", "fn f {}", "fn main() {}", "fn init() {}",
      "struct S { fn make() -> S }", "extenum E", "priv extenum E", "pub(all) extenum E",
      "fn T::op_get(self : T) {}", "fn f() { guard! true else { () }; g(_) }", "fn f() { label~: while true { break } }",
    ] {
    expect_accepted(source, "syntax_only.mbt")
    let lex = @lexer.tokens_from_string(source, comment=false)
    let tokens = lex.tokens.filter(t => !(t.0 is NEWLINE || t.0 is COMMENT(_)))
    let impls = @yacc_parser.structure(tokens)
    assert_false(impls.is_empty(), msg=source)
  }
}

///|
test "expression entry points preserve ASTs without contextual validation" {
  for
    source in [
      "g(((_)))", "(_).method()", "x.op_get()", "T::op_as_view", "x |> (fn(a) { a })",
      "x |> (((a : Int) => a))", "x is [u7le(v)]", "x is value..<=_", "x is (0 with value = 1)",
      "{ break }", "{ continue }", "label~: while true { break }", "{ guard! true else { () }; value }",
      "'\\x41'", "b\"\\u0041\"", "\"😀\\{g(_)}\"",
    ] {
    ignore(expect_expression(source))
  }
}

///|
fn expect_expression(source : String) -> @syntax.Expr raise {
  let lex = @lexer.tokens_from_string(source, comment=false)
  assert_true(lex.errors.is_empty(), msg=source)
  let (hand, reports) = @handrolled_parser.parse_expr(lex.tokens)
  assert_true(reports.is_empty(), msg=source)
  let tokens = lex.tokens.filter(t => !(t.0 is NEWLINE || t.0 is COMMENT(_)))
  let yacc = @yacc_parser.expression(tokens) catch {
    _ => fail("MoonYacc rejected \{source}")
  }
  let result = @untyped_cst.parse_expression(source)
  assert_true(result.diagnostics_view().is_empty(), msg=source)
  let (cst, reports) = result.to_expr()
  assert_true(reports.is_empty(), msg=source)
  assert_eq(result.root().source_span, (0, source.length()))
  @basic.show_loc.protect(Json, () => {
    assert_eq(hand.json_repr(), yacc.json_repr(), msg=source)
    assert_eq(hand.json_repr(), cst.unwrap().json_repr(), msg=source)
  })
  hand
}

///|
test "mbtx parsing and lowering preserve bodies without contextual validation" {
  let source = "---\r\n// 😀\r\nexperimental = true\r\n---\r\nfn init() {}\r\nlet value = \"😀\\{g(_)}\""
  for parser in [@parser.Handrolled, MoonYacc] {
    let (result, reports) = @parser.parse_mbtx_string(
      source,
      name="syntax_only.mbtx",
      parser~,
    )
    assert_true(reports.is_empty())
    assert_eq(result.body.length(), 2)
  }
  let result = @untyped_cst.parse_mbtx(source, name="syntax_only.mbtx")
  assert_true(result.diagnostics.is_empty())
  let (impls, reports) = result.body.to_impls()
  assert_true(reports.is_empty())
  assert_eq(impls.length(), 2)
  assert_eq(result.body.root().source_span.1, source.length())
  assert_eq(impls.head().unwrap().loc().start.fname, "syntax_only.mbtx")
  assert_eq(impls.head().unwrap().loc().start.lnum, 5)
}
