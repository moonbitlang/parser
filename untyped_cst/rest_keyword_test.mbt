///|
fn removed_syntax_reject_expr(source : String) -> Unit raise {
  consistency_reject_expr(source)
  let lex = @lexer.tokens_from_string(source, comment=true)
  let tokens = lex.tokens.filter(t => !(t.0 is (NEWLINE | COMMENT(_))))
  let accepted = try {
    ignore(@yacc_parser.expression(tokens))
    true
  } catch {
    _ => false
  }
  @test.assert_eq(accepted, false, msg=source)
}

///|
test "array rest aliases retain BinderAs in expressions and declarations" {
  for pattern in ["[.. as rest]", "[head, .. as rest, tail]"] {
    let expr = "match xs { " + pattern + " => rest; _ => [] }"
    assert_expr_ast_equiv(expr)
    assert_ast_equiv("fn f() { " + expr + " }")
    let parsed = @untyped_cst.parse_expression(expr)
    @test.assert_eq(
      api_has_kind(parsed.root(), kind => kind is DotDotBinder_BinderAs),
      true,
    )
  }
}

///|
test "malformed array rest aliases recover the following declaration" {
  removed_syntax_reject_expr("match xs { Some(.. as rest) => rest }")
  for pattern in ["[.. as]", "[.. as rest, ..other]", "[.. as extend]"] {
    let expr = "match xs { " + pattern + " => 0; _ => 42 }"
    removed_syntax_reject_expr(expr)
    for newline in ["\n", "\r\n"] {
      let source = "fn f() { " + expr + " } // keep" + newline + "fn after() {}"
      consistency_recover_declaration(source)
      let (impls, _) = @parser.parse_string(source, parser=Handrolled)
      guard impls.last()
        is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)) else {
        fail("array rest recovery lost the following declaration")
      }
    }
  }
}

///|
test "current array rest spreads and ordinary aliases remain accepted" {
  for
    pattern in [
      "[.. rest]", "[head, .. rest, tail]", "[..]", "[.._]", "[..CONST]", "[..@pkg.CONST]",
      "[..\"abc\"]", "[..b\"abc\"]", "[head as first, ..rest]", "[..rest] as whole",
    ] {
    let expr = "match xs { " + pattern + " => 0; _ => 42 }"
    assert_expr_ast_equiv(expr)
    assert_ast_equiv("fn f() { " + expr + " }")
    @test.assert_eq(
      api_has_kind(@untyped_cst.parse_expression(expr).root(), kind => {
        kind is DotDotBinder_BinderAs
      }),
      false,
    )
  }
}

///|
test "extend expression positions reject the hard keyword and retain source" {
  for
    expr in [
      "extend", "extend => 0", "(extend) => 0", "fn(extend : Int) {}", "{ extend: 0 }",
      "{ extend }", "f(extend=0)", "f(extend?=0)", "f(extend?)", "f(extend~)", "extend~: while true {}",
      "extend~~: {}", "obj..extend()", "T::extend", "match xs { extend => 0 }", "match xs { [..extend] => 0 }",
      "match xs { _ as extend => 0 }",
    ] {
    assert_expr_ast_equiv(expr.replace(old="extend", new="value"))
    removed_syntax_reject_expr(expr)
  }
  for expr in ["x.extend()", "@pkg.extend()"] {
    assert_expr_ast_equiv(expr)
  }
}

///|
test "hard keyword errors recover subsequent declarations" {
  for
    source in [
      "let extend = 0", "fn extend() {}", "struct S { extend: Int }", "using @pkg { extend }",
    ] {
    let source = source + "\nfn after() {}"
    consistency_recover_declaration(source)
    let (impls, reports) = @parser.parse_string(source, parser=Handrolled)
    @test.assert_eq(reports.is_empty(), false)
    guard impls.last()
      is Some(TopFuncDef(fun_decl={ name: { name: "after", .. }, .. }, ..)) else {
      fail("hard keyword recovery lost the following declaration: " + source)
    }
  }
}
