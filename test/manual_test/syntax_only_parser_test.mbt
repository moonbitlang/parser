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

///|
test "syntax-only forms preserve mbtx positions and survive formatting" {
  let name = "syntax_only.mbtx"
  for newline in ["\n", "\r\n"] {
    let header = "---" +
      newline +
      "// 😀" +
      newline +
      "experimental = true" +
      newline +
      "---" +
      newline
    for
      (declaration, marker) in [
        (
          "fn f() where { // 🐇" + newline + " reasoning: \"ok\" } {}",
          "reasoning",
        ),
        ("let s = \"😀\\x41\\o101\"", "\\x41\\o101"),
        ("using @pkg { value as renamed }", "value as renamed"),
        ("fn f(xs) { let [.. as rest] = xs; rest }", ".. as rest"),
        ("fn f() { for i = 0;; i = if flag { 1 } else { 2 } {} }", "if flag"),
        ("fn f() { for x in values |> transform {} }", "|>"),
        ("extenum E", "extenum E"),
        ("priv extenum E", "priv extenum E"),
        ("pub(all) extenum E", "pub(all) extenum E"),
        ("fn f() { \"😀\" |> (((x: Int) => x)) }", "|>"),
        ("fn T::op_get() {}", "op_get"),
        ("fn f() { \"😀\"..op_set(0, 1) }", "op_set"),
        ("let x = @pkg.T::op_as_view", "op_as_view"),
      ] {
      for prefix in ["", header] {
        let source = prefix + declaration + newline + "fn after() { 42 }"
        let (hand, reports) = @parser.parse_mbtx_string(source, name~)
        assert_true(reports.is_empty(), msg=source)
        let (yacc, reports) = @parser.parse_mbtx_string(
          source,
          name~,
          parser=MoonYacc,
        )
        assert_true(reports.is_empty(), msg=source)
        let parsed = @untyped_cst.parse_mbtx(source, name~)
        assert_true(parsed.diagnostics.is_empty(), msg=source)
        assert_eq(parsed.body.root().source_span, (0, source.length()))
        let (cst, reports) = parsed.body.to_impls()
        assert_true(reports.is_empty(), msg=source)
        @basic.show_loc.protect(Json, () => {
          let expected = Json(hand.body.map(item => item.json_repr()))
          assert_eq(
            Json(yacc.body.map(item => item.json_repr())),
            expected,
            msg=source,
          )
          assert_eq(
            Json(cst.map(item => item.json_repr())),
            expected,
            msg=source,
          )
        })
        assert_eq(cst.length(), 2)
        let first = cst.head().unwrap()
        let start = first.loc().start
        assert_eq(start.fname, name)
        assert_eq(start.lnum, if prefix.is_empty() { 1 } else { 5 })
        assert_eq(start.cnum, prefix.char_length())
        if marker == "reasoning" {
          guard first is TopFuncDef(where_clause=Some(clause), ..) else {
            fail("expected the function's where clause")
          }
          let label = clause.fields.head().unwrap().label
          assert_eq(label.loc.start.lnum, start.lnum + 1)
          assert_eq(label.name, "reasoning")
          assert_eq(label.loc.start.column(), 2)
          assert_eq(label.loc.end.column(), 11)
        }
        assert_true(
          cst.last()
          is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)),
        )
        let formatted = @fmt.format_mbtx(source, block_line=false)
        assert_true(formatted.contains(marker), msg=source)
        assert_eq(
          @fmt.format_mbtx(formatted, block_line=false),
          formatted,
          msg=source,
        )
        let (reparsed, reports) = @parser.parse_mbtx_string(
          formatted,
          name~,
          parser=MoonYacc,
        )
        assert_true(reports.is_empty(), msg=formatted)
        assert_eq(
          Json(reparsed.body.map(item => item.json_repr())),
          Json(hand.body.map(item => item.json_repr())),
          msg=formatted,
        )
      }
    }
  }
}
